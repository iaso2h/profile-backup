"""Tests for profileBackup.file_category.FileCategory."""

from __future__ import annotations

import os
import shutil
from pathlib import Path
import pytest

from profileBackup import file_category as file_category_module
from profileBackup.file_category import FileCategory

TS = "[5/07 08:03:09]"


def _write(path: Path, content: bytes = b"x", mtime: float | None = None) -> Path:
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_bytes(content)
    if mtime is not None:
        os.utime(path, (mtime, mtime))
    return path


def _watch_filter(_path):
    return True


def _make_category(
    output,
    parent_src,
    *,
    profile: str = "Prof",
    name: str = "Cat",
    enabled: bool = True,
    recursive: bool = True,
    silent: bool = False,
    filter_type: str = "include",
    pattern=None,
):
    return FileCategory(
        profileName=profile,
        categoryName=name,
        enabled=enabled,
        recursiveCopy=recursive,
        silentReport=silent,
        parentSrcPaths=parent_src,
        filterType=filter_type,
        filterPattern=_watch_filter if pattern is None else pattern,
        output=output,
    )


def _dest_parent(dest_path: Path, parent_src: Path, profile: str = "Prof", name: str = "Cat") -> Path:
    return Path(
        dest_path,
        profile,
        name,
        parent_src.anchor[:1],
        parent_src.relative_to(parent_src.anchor),
    )


def _copied_files(dest_parent: Path) -> set[str]:
    return {
        str(path.relative_to(dest_parent))
        for path in dest_parent.rglob("*")
        if path.is_file()
    }


@pytest.fixture
def sorted_scandir(monkeypatch):
    """Make os.scandir deterministic (sorted by entry name) for buffer assertions."""
    original = os.scandir

    class _SortedContext:
        def __init__(self, entries):
            self._entries = entries

        def __enter__(self):
            return iter(self._entries)

        def __exit__(self, *exc_info):
            return False

    def fake_scandir(path):
        with original(path) as iterator:
            entries = sorted(list(iterator), key=lambda entry: entry.name)
        return _SortedContext(entries)

    monkeypatch.setattr(file_category_module.os, "scandir", fake_scandir)


# ---------------------------------------------------------------------------
# Dry-run / copy behaviour and exact buffer lines
# ---------------------------------------------------------------------------
def test_dry_run_new_file_exact_buffer_lines_and_no_writes(session, tmp_path):
    parent = tmp_path / "src"
    _write(parent / "new.txt", b"12345")
    dest_parent = _dest_parent(session.config.dest_path, parent)
    category = _make_category(session.output, parent)

    buffer: list[str] = []
    result = category.backup(session, buffer)

    assert result is buffer
    assert buffer == [
        f"  {TS}[white]Checking up [green bold]Prof Cat[/green bold][/white]...",
        f"    {TS}[white]Checking up files for [green bold]Prof Cat[/green bold] inside folder: [yellow]{parent}[/yellow][/white]",
        "[white]    Found file: [yellow]new.txt[/yellow][/white]",
        f"    {TS}[white]Found [purple bold]1[/purple bold] files of [blue bold]5.00 B[/blue bold] for [green bold]Prof Cat[/green bold] files inside folder: [yellow]{parent}[/yellow][/white]",
        f"  {TS}[white]Found [purple bold]1[/purple bold] files of [blue bold]5.00 B[/blue bold] for [green bold]Prof Cat[/green bold].[/white]",
    ]
    assert category.backup_count == 1
    assert category.backup_size == 5
    assert session.total_backup_count == 1
    assert session.total_file_backup_size == 5
    assert not dest_parent.exists()
    assert not session.config.dest_path.exists()
    # A missing destination still records an empty sync list for the parent.
    assert session.sync_files_to_delete == {"Prof": {dest_parent: []}}


def test_dry_run_existing_changed_file_and_same_mtime_skip(session, tmp_path):
    parent = tmp_path / "src"
    src_changed = _write(parent / "changed.txt", b"1234567", mtime=1_700_000_000)
    src_same = _write(parent / "same.txt", b"old", mtime=1_600_000_000)
    dest_parent = _dest_parent(session.config.dest_path, parent)
    dst_changed = _write(dest_parent / "changed.txt", b"old", mtime=1_600_000_000)
    dst_same = _write(dest_parent / "same.txt", b"old", mtime=1_600_000_000)
    category = _make_category(session.output, parent)

    buffer: list[str] = []
    category.backup(session, buffer)

    assert (
        "[white]    Found file: [yellow]changed.txt[/yellow][/white][blue](7.00 B)[/blue]"
        in buffer
    )
    assert "[gray]    Skip unchanged file: same.txt[/gray]" in buffer
    assert category.backup_count == 1
    assert category.backup_size == 7
    # Dry run must not touch destination files.
    assert dst_changed.read_bytes() == b"old"
    assert dst_same.read_bytes() == b"old"
    assert dst_changed.stat().st_mtime == 1_600_000_000
    assert src_same.stat().st_mtime == dst_same.stat().st_mtime


def test_dry_run_same_mtime_single_file_exact_skip_buffer(session, tmp_path):
    parent = tmp_path / "src"
    _write(parent / "same.txt", b"old", mtime=1_600_000_000)
    dest_parent = _dest_parent(session.config.dest_path, parent)
    _write(dest_parent / "same.txt", b"old", mtime=1_600_000_000)
    category = _make_category(session.output, parent)

    buffer: list[str] = []
    category.backup(session, buffer)

    assert buffer == [
        f"  {TS}[white]Skipped [green bold]Prof Cat[/green bold][/white]...",
        f"    {TS}[white]Skipped files for [green bold]Prof Cat[/green bold] inside folder: [yellow]{parent}[/yellow][/white]",
        "[gray]    Skip unchanged file: same.txt[/gray]",
        f"    {TS}[white]Skipped [purple bold]0[/purple bold] files of [blue bold]0 B[/blue bold] for [green bold]Prof Cat {parent}[/green bold] files inside folder: [yellow]{parent}[/yellow][/white]",
        f"  {TS}[white]Skipped [purple bold]0[/purple bold] files of [blue bold]0 B[/blue bold] for [green bold]Prof Cat[/green bold].[/white]",
    ]
    assert category.backup_count == 0
    assert session.total_backup_count == 0


def test_real_new_file_exact_buffer_line_and_copy(session, tmp_path):
    session.config.dry_run = False
    parent = tmp_path / "src"
    src = _write(parent / "new.txt", b"12345")
    dest_parent = _dest_parent(session.config.dest_path, parent)
    category = _make_category(session.output, parent)

    buffer: list[str] = []
    category.backup(session, buffer)

    assert buffer == [
        f"  {TS}[white]Checking up [green bold]Prof Cat[/green bold][/white]...",
        f"    {TS}[white]Checking up files for [green bold]Prof Cat[/green bold] inside folder: [yellow]{parent}[/yellow][/white]",
        "[white]    Backing up file: [yellow]new.txt[/yellow][/white]",
        f"    {TS}[white]Backing up [purple bold]1[/purple bold] files of [blue bold]5.00 B[/blue bold] for [green bold]Prof Cat[/green bold] files inside folder: [yellow]{parent}[/yellow][/white]",
        f"  {TS}[white]Backing up [purple bold]1[/purple bold] files of [blue bold]5.00 B[/blue bold] for [green bold]Prof Cat[/green bold].[/white]",
    ]
    dst = dest_parent / "new.txt"
    assert dst.read_bytes() == b"12345"
    assert dst.stat().st_mtime == src.stat().st_mtime
    assert category.backup_count == 1
    assert session.total_file_backup_size == 5


def test_real_existing_changed_file_copies_with_size_line(session, tmp_path):
    session.config.dry_run = False
    parent = tmp_path / "src"
    _write(parent / "changed.txt", b"1234567", mtime=1_700_000_000)
    dest_parent = _dest_parent(session.config.dest_path, parent)
    dst = _write(dest_parent / "changed.txt", b"old", mtime=1_600_000_000)
    category = _make_category(session.output, parent)

    buffer: list[str] = []
    category.backup(session, buffer)

    assert (
        "[white]    Backing up file: [yellow]changed.txt[/yellow][/white][blue](7.00 B)[/blue]"
        in buffer
    )
    assert dst.read_bytes() == b"1234567"
    assert category.backup_count == 1
    assert category.backup_size == 7


def test_copy_overwrite_and_mtime_semantics(session, tmp_path):
    session.config.dry_run = False
    parent = tmp_path / "src"
    same_mtime = 1_600_000_000
    _write(parent / "same_mtime.txt", b"new-content", mtime=same_mtime)
    _write(parent / "diff_mtime.txt", b"new-content", mtime=1_700_000_000)
    dest_parent = _dest_parent(session.config.dest_path, parent)
    dst_same = _write(dest_parent / "same_mtime.txt", b"old", mtime=same_mtime)
    dst_diff = _write(dest_parent / "diff_mtime.txt", b"old", mtime=1_600_000_000)

    # copy_overwrite False: same mtime is skipped, different mtime is copied.
    category = _make_category(session.output, parent)
    buffer: list[str] = []
    category.backup(session, buffer)
    assert "[gray]    Skip unchanged file: same_mtime.txt[/gray]" in buffer
    assert any("diff_mtime.txt" in line and "Backing up file" in line for line in buffer)
    assert dst_same.read_bytes() == b"old"
    assert dst_diff.read_bytes() == b"new-content"
    assert category.backup_count == 1

    # Reset destination and run with copy_overwrite True: both are copied.
    dst_same.write_bytes(b"old")
    os.utime(dst_same, (same_mtime, same_mtime))
    dst_diff.write_bytes(b"old")
    os.utime(dst_diff, (1_600_000_000, 1_600_000_000))
    session.config.copy_overwrite = True
    session.reset_results()
    category2 = _make_category(session.output, parent)
    buffer2: list[str] = []
    category2.backup(session, buffer2)
    assert not any("Skip unchanged" in line for line in buffer2)
    assert category2.backup_count == 2
    assert dst_same.read_bytes() == b"new-content"
    assert dst_diff.read_bytes() == b"new-content"


# ---------------------------------------------------------------------------
# Destination layout
# ---------------------------------------------------------------------------
def test_destination_layout_profile_category_drive_and_relative_path(session, tmp_path):
    session.config.dry_run = False
    parent = tmp_path / "tree" / "source"
    _write(parent / "nested" / "file.txt", b"abc")
    category = _make_category(session.output, parent, profile="MyProfile", name="MyCategory")
    category.backup(session, [])

    expected = (
        Path(session.config.dest_path)
        / "MyProfile"
        / "MyCategory"
        / parent.anchor[:1]
        / parent.relative_to(parent.anchor)
        / "nested"
        / "file.txt"
    )
    assert expected.exists()
    assert expected.read_bytes() == b"abc"
    assert _copied_files(_dest_parent(session.config.dest_path, parent, "MyProfile", "MyCategory")) == {
        str(Path("nested") / "file.txt")
    }


def test_multiple_parent_source_paths_accumulate_counts_and_sync(session, tmp_path):
    session.config.dry_run = False
    root = tmp_path / "multi"
    first = root / "first"
    second = root / "second"
    _write(first / "a.txt", b"aa")
    _write(second / "b.txt", b"bbb")
    parents = map(Path, [str(first), str(second)])
    category = _make_category(session.output, parents)

    buffer: list[str] = []
    category.backup(session, buffer)

    assert category.backup_count == 2
    assert session.total_file_backup_size == 5
    assert _copied_files(_dest_parent(session.config.dest_path, first)) == {"a.txt"}
    assert _copied_files(_dest_parent(session.config.dest_path, second)) == {"b.txt"}
    assert set(session.sync_files_to_delete["Prof"]) == {
        _dest_parent(session.config.dest_path, first),
        _dest_parent(session.config.dest_path, second),
    }


# ---------------------------------------------------------------------------
# recursiveCopy and filter modes
# ---------------------------------------------------------------------------
def test_recursive_copy_on_copies_nested_tree(session, sorted_scandir, tmp_path):
    session.config.dry_run = False
    parent = tmp_path / "src"
    _write(parent / "top.txt", b"1")
    _write(parent / "sub" / "nested.txt", b"22")
    _write(parent / "sub" / "deep" / "deep.txt", b"333")
    category = _make_category(session.output, parent, recursive=True)

    category.backup(session, [])

    dest_parent = _dest_parent(session.config.dest_path, parent)
    assert _copied_files(dest_parent) == {
        "top.txt",
        str(Path("sub") / "nested.txt"),
        str(Path("sub") / "deep" / "deep.txt"),
    }
    assert category.backup_count == 3
    assert category.backup_size == 6


def test_recursive_copy_off_skips_directories_without_filtering_them(
    session, sorted_scandir, tmp_path
):
    session.config.dry_run = False
    parent = tmp_path / "src"
    _write(parent / "top.txt", b"1")
    _write(parent / "sub" / "nested.txt", b"22")
    seen = []

    def pattern(path: Path):
        seen.append(path)
        return True

    category = _make_category(
        session.output, parent, recursive=False, pattern=pattern
    )
    category.backup(session, [])

    dest_parent = _dest_parent(session.config.dest_path, parent)
    assert _copied_files(dest_parent) == {"top.txt"}
    assert category.backup_count == 1
    assert seen == [parent / "top.txt"]  # directories are never offered to the filter


def _make_filter_tree(tmp_path: Path) -> Path:
    parent = tmp_path / "filter"
    _write(parent / "top.txt", b"a")
    _write(parent / "top.log", b"bb")
    _write(parent / "sub" / "b.txt", b"ccc")
    _write(parent / "sub" / "skip.log", b"dddd")
    _write(parent / "sub" / "deep" / "c.txt", b"eeeee")
    return parent


def test_list_filters_top_level_include_and_exclude_quirks(
    session, sorted_scandir, tmp_path
):
    session.config.dry_run = False
    parent = _make_filter_tree(tmp_path)
    dest_path = session.config.dest_path

    include_cat = _make_category(
        session.output, parent, filter_type="include", pattern=["*.txt"]
    )
    include_cat.backup(session, [])
    include_dest = _dest_parent(dest_path, parent)
    # Include patterns do not list directories, so sub/ is pruned even though it
    # contains *.txt files.
    assert _copied_files(include_dest) == {"top.txt"}

    exclude_cat = _make_category(
        session.output,
        parent,
        name="ExcludeCat",
        filter_type="exclude",
        pattern=["*.log"],
    )
    exclude_cat.backup(session, [])
    exclude_dest = _dest_parent(dest_path, parent, name="ExcludeCat")
    # Top-level glob excludes only top.log; nested skip.log is *not* matched.
    assert _copied_files(exclude_dest) == {
        "top.txt",
        str(Path("sub") / "b.txt"),
        str(Path("sub") / "skip.log"),
        str(Path("sub") / "deep" / "c.txt"),
    }

    nested_exclude = _make_category(
        session.output,
        parent,
        name="NestedExclude",
        filter_type="exclude",
        pattern=["sub/*.log"],
    )
    nested_exclude.backup(session, [])
    nested_dest = _dest_parent(dest_path, parent, name="NestedExclude")
    assert _copied_files(nested_dest) == {
        "top.txt",
        "top.log",
        str(Path("sub") / "b.txt"),
        str(Path("sub") / "deep" / "c.txt"),
    }


@pytest.mark.parametrize(
    ("patterns", "expected"),
    [
        (
            # A nested pattern that matches the directory itself plus every
            # descendant: directories are all in matched_dirs, so nothing is
            # pruned and every matched file is copied.
            ["sub/**"],
            {
                str(Path("sub") / "b.txt"),
                str(Path("sub") / "skip.log"),
                str(Path("sub") / "deep" / "c.txt"),
            },
        ),
        (
            ["**/*"],
            {
                "top.txt",
                "top.log",
                str(Path("sub") / "b.txt"),
                str(Path("sub") / "skip.log"),
                str(Path("sub") / "deep" / "c.txt"),
            },
        ),
        (
            # "sub/*" matches children of sub but not sub itself; because sub is
            # not in matched_dirs, the whole subtree is pruned and nothing is copied.
            ["sub/*"],
            set(),
        ),
        (
            ["sub", "sub/*.txt"],
            {str(Path("sub") / "b.txt")},
        ),
    ],
)
def test_list_include_nested_pattern_characterization(
    session, sorted_scandir, tmp_path, patterns, expected
):
    session.config.dry_run = False
    parent = _make_filter_tree(tmp_path)
    category = _make_category(
        session.output,
        parent,
        name="NestedInclude",
        filter_type="include",
        pattern=patterns,
    )
    category.backup(session, [])
    dest_parent = _dest_parent(session.config.dest_path, parent, name="NestedInclude")
    assert _copied_files(dest_parent) == expected


def test_callable_filters_include_and_exclude(session, sorted_scandir, tmp_path):
    session.config.dry_run = False
    parent = tmp_path / "callable"
    _write(parent / "keep_top.txt", b"1")
    _write(parent / "drop_top.log", b"2")
    _write(parent / "sub" / "keep_nested.txt", b"3")
    _write(parent / "sub" / "drop_nested.log", b"4")
    _write(parent / "sub" / "deep" / "keep_deep.txt", b"5")

    include_calls = []

    def include_pattern(path: Path) -> bool:
        include_calls.append(path)
        return path.is_dir() or path.name.startswith("keep")

    include_cat = _make_category(
        session.output,
        parent,
        name="IncludeCallable",
        filter_type="include",
        pattern=include_pattern,
    )
    include_cat.backup(session, [])
    include_dest = _dest_parent(session.config.dest_path, parent, name="IncludeCallable")
    assert _copied_files(include_dest) == {
        "keep_top.txt",
        str(Path("sub") / "keep_nested.txt"),
        str(Path("sub") / "deep" / "keep_deep.txt"),
    }
    assert include_cat.backup_count == 3

    exclude_cat = _make_category(
        session.output,
        parent,
        name="ExcludeCallable",
        filter_type="exclude",
        pattern=lambda path: path.is_file() and path.name.endswith(".log"),
    )
    exclude_cat.backup(session, [])
    exclude_dest = _dest_parent(session.config.dest_path, parent, name="ExcludeCallable")
    assert _copied_files(exclude_dest) == {
        "keep_top.txt",
        str(Path("sub") / "keep_nested.txt"),
        str(Path("sub") / "deep" / "keep_deep.txt"),
    }
    assert exclude_cat.backup_count == 3


def test_callable_filter_break_quirk_aborts_siblings(session, sorted_scandir, tmp_path):
    session.config.dry_run = False
    parent = tmp_path / "break"
    _write(parent / "aa_file.txt", b"1")
    _write(parent / "bb_dir" / "inside.txt", b"2")
    _write(parent / "cc_file.txt", b"3")
    calls: list[Path] = []

    def pattern(path: Path) -> bool:
        calls.append(path)
        return path.name == "bb_dir"

    category = _make_category(
        session.output,
        parent,
        filter_type="exclude",
        pattern=pattern,
    )
    buffer: list[str] = []
    category.backup(session, buffer)

    dest_parent = _dest_parent(session.config.dest_path, parent)
    # aa_file is copied; bb_dir being excluded hits `break`, so cc_file is never seen.
    assert _copied_files(dest_parent) == {"aa_file.txt"}
    assert category.backup_count == 1
    assert calls == [parent / "aa_file.txt", parent / "bb_dir"]
    assert not any("cc_file.txt" in line for line in buffer)
    assert not (dest_parent / "bb_dir").exists()


def test_callable_include_break_quirk_aborts_siblings(session, sorted_scandir, tmp_path):
    session.config.dry_run = False
    parent = tmp_path / "include_break"
    _write(parent / "aa_file.txt", b"1")
    _write(parent / "bb_dir" / "inside.txt", b"2")
    _write(parent / "cc_file.txt", b"3")
    calls: list[Path] = []

    def pattern(path: Path) -> bool:
        calls.append(path)
        return path.name != "bb_dir"

    category = _make_category(
        session.output,
        parent,
        filter_type="include",
        pattern=pattern,
    )
    category.backup(session, [])
    dest_parent = _dest_parent(session.config.dest_path, parent)
    assert _copied_files(dest_parent) == {"aa_file.txt"}
    assert category.backup_count == 1
    assert calls == [parent / "aa_file.txt", parent / "bb_dir"]


def test_filtered_file_uses_continue_not_break(session, sorted_scandir, tmp_path):
    session.config.dry_run = False
    parent = tmp_path / "continue"
    _write(parent / "aa_drop.txt", b"1")
    _write(parent / "bb_keep.txt", b"2")
    calls: list[Path] = []

    def pattern(path: Path) -> bool:
        calls.append(path)
        return path.name == "aa_drop.txt"

    category = _make_category(
        session.output, parent, filter_type="exclude", pattern=pattern
    )
    category.backup(session, [])
    dest_parent = _dest_parent(session.config.dest_path, parent)
    assert _copied_files(dest_parent) == {"bb_keep.txt"}
    assert category.backup_count == 1
    assert calls == [parent / "aa_drop.txt", parent / "bb_keep.txt"]


# ---------------------------------------------------------------------------
# Permission-error paths
# ---------------------------------------------------------------------------
def test_existing_dst_copy_permission_error_skips_file_and_continues(
    session, sorted_scandir, tmp_path, monkeypatch
):
    session.config.dry_run = False
    parent = tmp_path / "perm_existing"
    _write(parent / "aa_bad.txt", b"new-bad", mtime=1_700_000_000)
    _write(parent / "bb_good.txt", b"new-good", mtime=1_700_000_000)
    dest_parent = _dest_parent(session.config.dest_path, parent)
    bad_dst = _write(dest_parent / "aa_bad.txt", b"old-bad", mtime=1_600_000_000)
    good_dst = _write(dest_parent / "bb_good.txt", b"old-good", mtime=1_600_000_000)
    real_copy2 = shutil.copy2

    def fake_copy2(src, dst, *args, **kwargs):
        if Path(src).name == "aa_bad.txt":
            raise PermissionError("denied")
        return real_copy2(src, dst, *args, **kwargs)

    monkeypatch.setattr(file_category_module.shutil, "copy2", fake_copy2)
    category = _make_category(session.output, parent)
    buffer: list[str] = []
    category.backup(session, buffer)

    assert "[red]    Skip file due to permission error: [yellow]aa_bad.txt[/yellow][/red]" in buffer
    assert any("bb_good.txt" in line and "Backing up file" in line for line in buffer)
    assert category.backup_count == 1
    assert bad_dst.read_bytes() == b"old-bad"
    assert good_dst.read_bytes() == b"new-good"


@pytest.mark.parametrize("stage", ["copy2", "makedirs"])
def test_new_file_permission_error_aborts_directory_with_exact_message(
    session, sorted_scandir, tmp_path, monkeypatch, stage
):
    session.config.dry_run = False
    parent = tmp_path / f"perm_{stage}"
    _write(parent / "aa_first.txt", b"1")
    _write(parent / "bb_fail.txt", b"22")
    _write(parent / "cc_later.txt", b"333")
    real_copy2 = shutil.copy2
    real_makedirs = os.makedirs

    def fake_copy2(src, dst, *args, **kwargs):
        if Path(src).name == "bb_fail.txt":
            raise PermissionError("denied")
        return real_copy2(src, dst, *args, **kwargs)

    def fake_makedirs(path, *args, **kwargs):
        raise PermissionError("cannot create")

    if stage == "copy2":
        monkeypatch.setattr(file_category_module.shutil, "copy2", fake_copy2)
    else:
        monkeypatch.setattr(file_category_module.os, "makedirs", fake_makedirs)

    report_calls: list[tuple[tuple, dict]] = []
    monkeypatch.setattr(
        session.output, "report", lambda *args, **kwargs: report_calls.append((args, kwargs))
    )
    category = _make_category(session.output, parent)
    buffer: list[str] = []
    category.backup(session, buffer)

    expected_message = (
        f"[red]    Skip directory due to permission error: [yellow]{parent}[/yellow][/red]"
    )
    assert report_calls == [((expected_message,), {})]

    dest_parent = _dest_parent(session.config.dest_path, parent)
    if stage == "copy2":
        # aa_first succeeded before bb_fail aborted the directory; cc_later never ran.
        assert category.backup_count == 1
        assert _copied_files(dest_parent) == {"aa_first.txt"}
        assert not (dest_parent / "cc_later.txt").exists()
    else:
        assert category.backup_count == 0
        assert not dest_parent.exists()
        assert buffer == [
            f"  {TS}[white]Skipped [green bold]Prof Cat[/green bold][/white]...",
            f"    {TS}[white]Skipped files for [green bold]Prof Cat[/green bold] inside folder: [yellow]{parent}[/yellow][/white]",
            f"    {TS}[white]Skipped [purple bold]0[/purple bold] files of [blue bold]0 B[/blue bold] for [green bold]Prof Cat {parent}[/green bold] files inside folder: [yellow]{parent}[/yellow][/white]",
            f"  {TS}[white]Skipped [purple bold]0[/purple bold] files of [blue bold]0 B[/blue bold] for [green bold]Prof Cat[/green bold].[/white]",
        ]


# ---------------------------------------------------------------------------
# Sync recording and iter_sync
# ---------------------------------------------------------------------------
def test_sync_recording_stale_files_empty_dirs_and_parents(session, sorted_scandir, tmp_path):
    session.config.dry_run = False
    parent = tmp_path / "sync_src"
    _write(parent / "keep.txt", b"keep")
    _write(parent / "sub" / "keep_nested.txt", b"nested")
    dest_parent = _dest_parent(session.config.dest_path, parent)
    # Matching destination files.
    _write(dest_parent / "keep.txt", b"old")
    _write(dest_parent / "sub" / "keep_nested.txt", b"old")
    # Stale files and directories.
    stale_top = _write(dest_parent / "stale_top.txt", b"x")
    stale_nested = _write(dest_parent / "sub" / "stale_nested.txt", b"y")
    empty_dir = dest_parent / "extra_empty"
    empty_dir.mkdir()
    only_stale_dir = dest_parent / "only_stale"
    stale_in_only_stale = _write(only_stale_dir / "old.txt", b"z")
    nested_empty_parent = dest_parent / "parent_only_empty"
    nested_empty_child = nested_empty_parent / "empty_child"
    nested_empty_child.mkdir(parents=True)

    category = _make_category(session.output, parent)
    category.backup(session, [])

    recorded = session.sync_files_to_delete["Prof"][dest_parent]
    expected = {
        stale_top,
        stale_nested,
        empty_dir,
        stale_in_only_stale,
        nested_empty_child,
    }
    assert set(recorded) == expected
    assert len(recorded) == len(expected)  # no duplicates
    # A directory that merely contains stale files is not marked; its file is.
    assert only_stale_dir not in recorded
    # A parent that only contains an empty directory is not marked; the leaf is.
    assert nested_empty_parent not in recorded
    assert list(session.sync_files_to_delete["Prof"]) == [dest_parent]


def test_sync_missing_destination_records_empty_list(session, tmp_path):
    parent = tmp_path / "sync_missing_src"
    _write(parent / "a.txt", b"a")
    category = _make_category(session.output, parent)
    category.backup(session, [])
    dest_parent = _dest_parent(session.config.dest_path, parent)
    assert session.sync_files_to_delete == {"Prof": {dest_parent: []}}

    # Direct iter_sync call on a missing destination also returns [].
    assert category.iter_sync({"a.txt"}, dest_parent) == []


def test_sync_disabled_does_not_record(session, tmp_path):
    session.config.copy_sync = False
    parent = tmp_path / "nosync_src"
    _write(parent / "a.txt", b"a")
    dest_parent = _dest_parent(session.config.dest_path, parent)
    _write(dest_parent / "stale.txt", b"stale")
    category = _make_category(session.output, parent)
    category.backup(session, [])
    assert session.sync_files_to_delete == {}


def test_sync_excluded_source_file_in_destination_is_stale(session, tmp_path):
    session.config.dry_run = False
    parent = tmp_path / "filtered_sync_src"
    _write(parent / "keep.txt", b"keep")
    _write(parent / "skip.txt", b"skip")
    dest_parent = _dest_parent(session.config.dest_path, parent)
    _write(dest_parent / "skip.txt", b"stale-copy")
    category = _make_category(
        session.output,
        parent,
        filter_type="include",
        pattern=lambda path: path.name == "keep.txt",
    )
    category.backup(session, [])
    recorded = session.sync_files_to_delete["Prof"][dest_parent]
    assert recorded == [dest_parent / "skip.txt"]


def test_iter_sync_direct_with_top_parent_dst_and_nested_paths(session, tmp_path):
    parent_src = tmp_path / "direct_src"
    _write(parent_src / "a.txt", b"a")
    dest_parent = _dest_parent(session.config.dest_path, parent_src)
    dest_sub = dest_parent / "sub"
    kept = _write(dest_sub / "kept.txt", b"kept")
    stale = _write(dest_sub / "stale.txt", b"stale")
    empty = dest_sub / "empty"
    empty.mkdir()
    _write(dest_parent / "also_stale.txt", b"stale")

    category = _make_category(session.output, parent_src)
    relative = {str(Path("sub") / "kept.txt")}
    result = category.iter_sync(relative, dest_sub, top_parent_dst_path=dest_parent)
    assert set(result) == {stale, empty}


def test_iter_copy_direct_respects_top_parent_src_prefix(session, tmp_path):
    session.config.dry_run = False
    top = tmp_path / "top"
    sub = top / "sub"
    _write(sub / "file.txt", b"abc")
    dest_parent = tmp_path / "direct_dest"
    category = _make_category(session.output, top)
    buffer: list[str] = []
    count, size, returned = category.iter_copy(
        session,
        parent_src_path=sub,
        parent_dst_path=dest_parent,
        matched_filter_paths=set(),
        buffer=buffer,
        top_parent_src_path=top,
    )
    assert count == 1
    assert size == 3
    assert returned is buffer
    assert (dest_parent / "sub" / "file.txt").read_bytes() == b"abc"
    assert any(f"sub{os.sep}file.txt" in line for line in buffer)


# ---------------------------------------------------------------------------
# State carry-over and output mute behaviour
# ---------------------------------------------------------------------------
def test_back_to_back_runs_do_not_carry_over_relative_paths_or_counts(
    session, sorted_scandir, tmp_path
):
    session.config.dry_run = True
    parent = tmp_path / "state_src"
    a_src = _write(parent / "a.txt", b"aaa", mtime=1_700_000_000)
    _write(parent / "b.txt", b"bbbb", mtime=1_700_000_000)
    dest_parent = _dest_parent(session.config.dest_path, parent)
    dest_a = _write(dest_parent / "a.txt", b"old", mtime=1_600_000_000)
    dest_b = _write(dest_parent / "b.txt", b"old", mtime=1_700_000_000)
    category = _make_category(session.output, parent)

    buffer1: list[str] = []
    category.backup(session, buffer1)
    assert category.backup_count == 1  # a differs; b unchanged
    assert session.sync_files_to_delete["Prof"][dest_parent] == []

    # Remove b from the source: on the next run a.txt must not be stale, while
    # the destination's b.txt must be, proving _relative_paths was reset.
    (parent / "b.txt").unlink()
    buffer2: list[str] = []
    category.backup(session, buffer2)

    assert category.backup_count == 1
    assert any("a.txt" in line for line in buffer2)
    assert dest_b not in buffer2
    assert set(session.sync_files_to_delete["Prof"][dest_parent]) == {dest_b}
    assert len(session.sync_files_to_delete["Prof"][dest_parent]) == 1
    assert session.total_backup_count == 2
    assert dest_a.read_bytes() == b"old"
    assert dest_b.read_bytes() == b"old"


def test_backup_sets_output_silent_from_silent_report_without_restoring(
    session, tmp_path
):
    parent = tmp_path / "silent_src"
    parent.mkdir()
    assert session.output.silent is False

    quiet = _make_category(session.output, parent, name="Quiet", silent=True)
    quiet.backup(session, [])
    assert session.output.silent is True

    loud = _make_category(session.output, parent, name="Loud", silent=False)
    loud.backup(session, [])
    assert session.output.silent is False


# ---------------------------------------------------------------------------
# Username anonymization in destination paths
# ---------------------------------------------------------------------------
def test_anonymize_destination_path_replaces_real_c_drive_user():
    anonymize = file_category_module.anonymize_destination_path
    dst = Path("X", "Profiles", "P", "Cat", "C", "Users", "foo", "AppData", "a.txt")
    result = anonymize(dst, replacement="Admin", user_dirs={"foo", "bar"})
    assert result == Path("X", "Profiles", "P", "Cat", "C", "Users", "Admin", "AppData", "a.txt")


def test_anonymize_destination_path_case_insensitive_and_multiple_users():
    anonymize = file_category_module.anonymize_destination_path
    assert anonymize(
        Path("D", "P", "Cat", "C", "users", "FOO", "x"), replacement="Admin", user_dirs={"foo"}
    ) == Path("D", "P", "Cat", "C", "users", "Admin", "x")
    # Every real-user occurrence is replaced, not just the first.
    result = anonymize(
        Path("D", "P", "C", "Users", "bar", "C", "Users", "foo", "x"),
        replacement="Admin",
        user_dirs={"foo", "bar"},
    )
    assert result == Path("D", "P", "C", "Users", "Admin", "C", "Users", "Admin", "x")


def test_anonymize_destination_path_leaves_non_c_drives_and_unknown_users():
    anonymize = file_category_module.anonymize_destination_path
    dst = Path("X", "P", "Cat", "D", "Users", "foo", "x")
    assert anonymize(dst, replacement="Admin", user_dirs={"foo"}) == dst
    dst_c = Path("X", "P", "Cat", "C", "Users", "unknown", "x")
    assert anonymize(dst_c, replacement="Admin", user_dirs={"foo", "bar"}) == dst_c
    # System directories like Public are never in user_dirs, so they pass through.
    dst_public = Path("X", "P", "Cat", "C", "Users", "Public", "x")
    assert anonymize(dst_public, replacement="Admin", user_dirs={"foo"}) == dst_public


def test_backup_anonymizes_c_drive_user_destination(session, monkeypatch, tmp_path):
    users_idx = [i for i, part in enumerate(tmp_path.parts) if part.casefold() == "users"]
    if not users_idx or len(tmp_path.parts) <= users_idx[0] + 1:
        pytest.skip("tmp_path is not under C:/Users/<user>")
    real_user = tmp_path.parts[users_idx[0] + 1]

    monkeypatch.setattr(
        file_category_module, "discover_user_dirs", lambda: {real_user, "foo", "bar"}
    )
    session.config.anonymize_username = "Admin"

    parent = tmp_path / "anon_src"
    _write(parent / "a.txt", b"aaa", mtime=1_700_000_000)
    category = _make_category(session.output, parent)
    category.backup(session, [])

    recorded_parents = list(session.sync_files_to_delete["Prof"].keys())
    assert len(recorded_parents) == 1
    recorded = recorded_parents[0]
    # The source-derived part of the destination is anonymized; the dest root
    # itself may still live under the real user's temp folder.
    rel = recorded.relative_to(Path(session.config.dest_path, "Prof", "Cat"))
    assert rel.parts[:3] == ("C", "Users", "Admin")
    assert real_user.casefold() not in [part.casefold() for part in rel.parts[3:]]
    # The raw destination layout (without anonymization) is unchanged elsewhere.
    expected = _dest_parent(session.config.dest_path, parent)
    assert expected != recorded  # anonymization actually changed the path


def test_anonymization_disabled_keeps_original_destination(session, monkeypatch, tmp_path):
    session.config.anonymize_username = None
    discovered = []
    monkeypatch.setattr(file_category_module, "discover_user_dirs", lambda: discovered.append(1) or set())
    parent = tmp_path / "raw_src"
    _write(parent / "a.txt", b"aaa", mtime=1_700_000_000)
    category = _make_category(session.output, parent)
    category.backup(session, [])
    recorded = list(session.sync_files_to_delete["Prof"].keys())[0]
    assert recorded == _dest_parent(session.config.dest_path, parent)
    assert discovered == []  # discovery never ran


# ---------------------------------------------------------------------------
# Backup destination exclusion
# ---------------------------------------------------------------------------
def test_nested_profiles_app_dir_is_copied(session, sorted_scandir, tmp_path):
    # A legitimate application-data directory named "Profiles" (e.g. the
    # Obsidian recipe's .../ObsidianPlugins/Data/Profiles) must be backed up.
    session.config.dry_run = False
    parent = tmp_path / "app_src"
    _write(parent / "keep" / "file.txt", b"k")
    _write(parent / "Profiles" / "inner" / "app-data.bin", b"a")
    category = _make_category(
        session.output, parent, filter_type="exclude", pattern=[]
    )
    category.backup(session, [])

    dest_parent = _dest_parent(session.config.dest_path, parent)
    assert _copied_files(dest_parent) == {
        "keep\\file.txt",
        "Profiles\\inner\\app-data.bin",
    }


def test_destination_directory_inside_source_is_skipped(session, sorted_scandir, tmp_path):
    # A source tree containing the backup destination itself must never copy or
    # analyse the real backup output.
    session.config.dry_run = False
    parent = tmp_path / "wide_src"
    _write(parent / "keep" / "file.txt", b"k")
    _write(session.config.dest_path / "real-backup.dummy", b"b")
    category = _make_category(
        session.output, parent, filter_type="exclude", pattern=[]
    )
    category.backup(session, [])

    dest_parent = _dest_parent(session.config.dest_path, parent)
    assert _copied_files(dest_parent) == {"keep\\file.txt"}
    assert (dest_parent / "Profiles").exists() is False


def test_source_root_inside_destination_is_excluded_without_sync(session, tmp_path):
    source = session.config.dest_path / "sub"
    _write(source / "data.bin", b"d")
    category = _make_category(session.output, source)
    buffer: list[str] = []
    category.backup(session, buffer)

    assert any(
        "Excluded backup destination directory from analysis" in line for line in buffer
    )
    assert category.backup_count == 0
    # No sync entry is recorded for the excluded source, so its destination can
    # never be flagged as stale.
    assert session.sync_files_to_delete == {}


def test_glob_filter_drops_matches_inside_destination(session, sorted_scandir, tmp_path):
    session.config.dry_run = False
    parent = tmp_path / "glob_excl_src"
    _write(parent / "keep" / "b.txt", b"k")
    _write(session.config.dest_path / "a.txt", b"b")
    category = _make_category(
        session.output, parent, filter_type="include", pattern=["**"]
    )
    category.backup(session, [])

    dest_parent = _dest_parent(session.config.dest_path, parent)
    assert _copied_files(dest_parent) == {"keep\\b.txt"}


def test_duplicate_anonymized_destination_excludes_later_source(
    session, monkeypatch, tmp_path
):
    # Two sources anonymizing onto the same destination would overwrite files
    # and flag the first source's unique files as stale; the later source must
    # be excluded.
    session.config.anonymize_username = "Admin"
    monkeypatch.setattr(
        file_category_module,
        "anonymize_destination_path",
        lambda dst_path, *, replacement, user_dirs: Path("COLLIDED"),
    )
    first = tmp_path / "first_src"
    second = tmp_path / "second_src"
    _write(first / "a.txt", b"1", mtime=1_700_000_000)
    _write(second / "b.txt", b"2", mtime=1_700_000_000)
    category = _make_category(
        session.output, (path for path in [first, second])
    )
    buffer: list[str] = []
    category.backup(session, buffer)

    assert category.backup_count == 1
    assert any(
        "Excluded source with duplicate anonymized destination" in line for line in buffer
    )
    recorded = list(session.sync_files_to_delete["Prof"].keys())
    assert len(recorded) == 1
    assert recorded[0].name == "COLLIDED"


def test_iter_copy_direct_guard_for_destination_root(session, tmp_path):
    parent = tmp_path / "direct_src"
    _write(parent / "a.txt", b"1", mtime=1_700_000_000)
    category = _make_category(session.output, parent)
    count, size, buffer = category.iter_copy(
        session,
        parent,
        _dest_parent(session.config.dest_path, parent),
        set(),
        [],
        dest_root=parent,
    )
    assert (count, size) == (0, 0)
    assert buffer == []
