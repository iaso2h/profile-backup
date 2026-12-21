"""Tests for profileBackup.cli and profileBackup.__main__."""

from __future__ import annotations

import os
import subprocess
import sys
from pathlib import Path
from types import SimpleNamespace

import pytest

from profileBackup import cli
from profileBackup.output import human_readable_size
from profileBackup.profile import RecipeBook

TS = "[5/07 08:03:09]"


# ---------------------------------------------------------------------------
# Helpers / fixtures
# ---------------------------------------------------------------------------
def _partition(device: str, mountpoint: str, fstype: str, opts: str):
    return SimpleNamespace(
        device=device, mountpoint=mountpoint, fstype=fstype, opts=opts
    )


@pytest.fixture
def fake_partitions(monkeypatch):
    entries: list[SimpleNamespace] = []
    monkeypatch.setattr(
        cli, "psutil", SimpleNamespace(disk_partitions=lambda: list(entries))
    )
    return entries


@pytest.fixture
def fake_beaupy(monkeypatch):
    class Abort(Exception):
        pass

    class Config:
        raise_on_interrupt = False
        raise_on_escape = False

    class FakeBeaupy:
        def __init__(self):
            self.events: list[tuple[str, tuple, dict]] = []
            self.select_results: list = []
            self.select_multiple_results: list = []
            self.confirm_results: list = []
            self.prompt_results: list = []

        @staticmethod
        def _pop(results, name):
            if not results:
                raise AssertionError(f"unexpected beaupy.{name} call")
            value = results.pop(0)
            if isinstance(value, BaseException):
                raise value
            if isinstance(value, type) and issubclass(value, BaseException):
                raise value()
            return value

        def select(self, *args, **kwargs):
            self.events.append(("select", args, kwargs))
            return self._pop(self.select_results, "select")

        def select_multiple(self, *args, **kwargs):
            self.events.append(("select_multiple", args, kwargs))
            return self._pop(self.select_multiple_results, "select_multiple")

        def confirm(self, *args, **kwargs):
            self.events.append(("confirm", args, kwargs))
            return self._pop(self.confirm_results, "confirm")

        def prompt(self, *args, **kwargs):
            self.events.append(("prompt", args, kwargs))
            return self._pop(self.prompt_results, "prompt")

    FakeBeaupy.Abort = Abort
    FakeBeaupy.Config = Config
    fake = FakeBeaupy()
    monkeypatch.setattr(cli, "beaupy", fake)
    return fake


def _console_text(output) -> str:
    return output.console.file.getvalue()


class StubCategory:
    """Category that mimics FileCategory's count/size/session-total updates."""

    def __init__(self, count: int = 0, size: int = 0, enabled: bool = True):
        self.enabled = enabled
        self.offer_count = count
        self.offer_size = size
        self.backup_count = 0
        self.backup_size = 0
        self.calls = 0

    def backup(self, session, buffer):
        self.calls += 1
        self.backup_count = self.offer_count
        self.backup_size = self.offer_size
        session.total_backup_count += self.offer_count
        session.total_file_backup_size += self.offer_size
        return buffer


def _profile(name: str, *, enabled: bool = True, categories=()):
    return SimpleNamespace(
        profile_name=name,
        enabled=enabled,
        categories=list(categories),
        backup_count=0,
        backup_size=0,
    )


def _book(*profiles) -> RecipeBook:
    book = RecipeBook()
    for profile in profiles:
        book.register(profile)
    return book


def _spy_reports(monkeypatch, output, *, delegate: bool = True):
    calls: list[tuple[tuple, dict]] = []
    original = output.report

    def spy(*args, **kwargs):
        calls.append((args, kwargs))
        if delegate:
            return original(*args, **kwargs)
        return None

    monkeypatch.setattr(output, "report", spy)
    return calls


def _reported_strings(calls) -> list:
    return [args[0] if len(args) == 1 else args for args, _kwargs in calls]



# ---------------------------------------------------------------------------
# Drive discovery helpers
# ---------------------------------------------------------------------------
def test_find_removable_drives_and_ntfs_drive_letters(fake_partitions):
    fake_partitions.extend(
        [
            _partition("E:\\", "E:\\", "NTFS", "rw,removable"),
            _partition("C:\\", "C:\\", "NTFS", "rw,fixed"),
            _partition("F:\\", "F:\\", "FAT32", "rw,removable"),
            _partition("G:\\", "G:\\", "ntfs", "rw,fixed"),
        ]
    )
    rich, raw = cli.find_removable_drives()
    assert raw == ["E:\\", "F:\\"]
    assert rich == ["[blue]E:\\", "[blue]F:\\"]
    assert cli.ntfs_drive_letters() == ["E", "C"]


# ---------------------------------------------------------------------------
# Individual prompt helpers
# ---------------------------------------------------------------------------
@pytest.mark.parametrize(("index", "expected_sync"), [(0, True), (1, False), (2, False)])
def test_choose_copy_mode_maps_index_to_copy_sync(
    session, fake_beaupy, index, expected_sync
):
    fake_beaupy.select_results = [index]
    session.config.copy_sync = not expected_sync
    cli._choose_copy_mode(session)

    assert session.config.copy_sync is expected_sync
    assert fake_beaupy.events == [
        ("select", (["Sync", "Update"],), {"return_index": True})
    ]
    assert "Select copy mode" in _console_text(session.output)


def test_choose_profiles_uses_enabled_names_and_kwargs(
    session, fake_beaupy, monkeypatch
):
    monkeypatch.setattr(cli, "console_line_count", lambda: 17)
    book = _book(
        _profile("P1"),
        _profile("P2", enabled=False),
        _profile("P3"),
    )
    fake_beaupy.select_multiple_results = [["P3", "P1"]]
    chosen = cli._choose_profiles(session, book)

    assert chosen == ["P3", "P1"]
    assert fake_beaupy.events == [
        (
            "select_multiple",
            (["P1", "P3"],),
            {
                "tick_character": "■",
                "ticked_indices": [0, 1],
                "minimal_count": 1,
                "pagination": True,
                "page_size": 17,
            },
        )
    ]
    assert "Select profile to back up:" in _console_text(session.output)


@pytest.mark.parametrize(("answer", "expected_dry_run"), [(True, True), (False, False)])
def test_confirm_dry_run_mapping(session, fake_beaupy, tmp_path, answer, expected_dry_run):
    destination = tmp_path / "Destination"
    session.config.dry_run = not expected_dry_run
    fake_beaupy.confirm_results = [answer]
    cli._confirm_dry_run(session, destination)

    assert session.config.dry_run is expected_dry_run
    assert fake_beaupy.events == [
        (
            "confirm",
            (
                f"Backing up file in [yellow]{destination}[/yellow]. Do you want to run in [purple bold]dry run mode[/purple bold] first?",
            ),
            {
                "yes_text": "[blue]Yes. I just want to preview the result.[/blue]",
                "no_text": "[blue]No. Back up my files right away.[/blue]",
                "default_is_yes": True,
            },
        )
    ]


# ---------------------------------------------------------------------------
# Destination selection
# ---------------------------------------------------------------------------
def _destination_options(cwd: Path, removable_raw: list[str]) -> list[str]:
    options = ["[blue]" + mountpoint for mountpoint in removable_raw]
    options.append(f"[blue]Current Working Directory([yellow]{cwd}\\\\[/yellow])[/blue]")
    options.append("[blue]Custom Path[/blue]")
    return options


@pytest.mark.parametrize("case", ["removable0", "removable1", "cwd", "custom_existing"])
def test_choose_destination_mapping(
    session, fake_beaupy, fake_partitions, tmp_path, case
):
    fake_partitions.extend(
        [
            _partition("E:\\", "E:\\", "NTFS", "rw,removable"),
            _partition("F:\\", "F:\\", "FAT32", "rw,removable"),
            _partition("C:\\", "C:\\", "NTFS", "rw,fixed"),
        ]
    )
    options = _destination_options(tmp_path, ["E:\\", "F:\\"])
    assert options == [
        "[blue]E:\\",
        "[blue]F:\\",
        f"[blue]Current Working Directory([yellow]{tmp_path}\\\\[/yellow])[/blue]",
        "[blue]Custom Path[/blue]",
    ]
    cwd_index = len(options) - 2  # 2
    custom_index = len(options) - 1  # 3

    if case == "removable0":
        fake_beaupy.select_results = [0]
        expected = Path("E:\\", "Profiles")
    elif case == "removable1":
        fake_beaupy.select_results = [1]
        expected = Path("F:\\", "Profiles")
    elif case == "cwd":
        fake_beaupy.select_results = [cwd_index]
        expected = Path(tmp_path, "Profiles")
    else:
        existing = tmp_path / "ExistingParent"
        existing.mkdir()
        fake_beaupy.select_results = [custom_index]
        fake_beaupy.prompt_results = [str(existing)]
        expected = Path(existing, "Profiles")

    result = cli._choose_destination(session)

    assert result == expected
    assert session.config.dest_path == expected
    assert fake_beaupy.events[0] == (
        "select",
        (options,),
        {"return_index": True},
    )
    if case == "custom_existing":
        assert fake_beaupy.events[1] == (
            "prompt",
            ("Input the parent folder path you want store your profiles in:",),
            {},
        )
    else:
        assert len(fake_beaupy.events) == 1
    assert not any(event[0] == "confirm" for event in fake_beaupy.events)
    assert "Choose the path to store the files:" in _console_text(session.output)


def test_choose_destination_custom_nonexistent_anchor_quirk(
    session, fake_beaupy, fake_partitions, tmp_path
):
    fake_partitions.append(_partition("C:\\", "C:\\", "NTFS", "rw,fixed"))
    options = _destination_options(tmp_path, [])
    assert options == [
        f"[blue]Current Working Directory([yellow]{tmp_path}\\\\[/yellow])[/blue]",
        "[blue]Custom Path[/blue]",
    ]
    existing = tmp_path / "ExistingAfterRetry"
    existing.mkdir()
    new_dir = tmp_path / "DoesNotExistYet"
    fake_beaupy.select_results = [len(options) - 1]  # custom path
    fake_beaupy.prompt_results = [str(new_dir), str(existing)]

    result = cli._choose_destination(session)

    # ntfs_drive_letters returns single letters ("C"), while Path.anchor is "C:\\",
    # so the anchor membership test never matches and the path is rejected.
    assert result == Path(existing, "Profiles")
    assert session.config.dest_path == Path(existing, "Profiles")
    assert [event[0] for event in fake_beaupy.events] == ["select", "prompt", "prompt"]
    assert fake_beaupy.events[0][1] == (options,)
    assert all(event[1] == ("Input the parent folder path you want store your profiles in:",) for event in fake_beaupy.events[1:])
    assert not any(event[0] == "confirm" for event in fake_beaupy.events)
    console = _console_text(session.output)
    assert console.count("Invalid path. Please try again.") == 1
    assert not new_dir.exists()


@pytest.mark.parametrize("answer", [True, False])
def test_choose_destination_custom_confirm_branch_when_anchor_is_in_drive_list(
    session, fake_beaupy, fake_partitions, tmp_path, monkeypatch, answer
):
    fake_partitions.append(_partition("C:\\", "C:\\", "NTFS", "rw,fixed"))
    anchor = str(Path(tmp_path).anchor)  # e.g. "C:\\"
    monkeypatch.setattr(cli, "ntfs_drive_letters", lambda: [anchor])
    new_dir = tmp_path / "BrandNewFolder"
    options = _destination_options(tmp_path, [])
    fake_beaupy.select_results = [len(options) - 1]
    fake_beaupy.prompt_results = [str(new_dir)]
    fake_beaupy.confirm_results = [answer]
    initial_dest = session.config.dest_path

    if answer:
        result = cli._choose_destination(session)
        assert result == Path(new_dir, "Profiles")
        assert session.config.dest_path == Path(new_dir, "Profiles")
        # The prompt asks about creating the folder but does not create it.
        assert not new_dir.exists()
    else:
        with pytest.raises(SystemExit) as exc_info:
            cli._choose_destination(session)
        assert exc_info.value.code == 1
        assert session.config.dest_path == initial_dest
        assert "Abort by user" in _console_text(session.output)

    confirm_events = [event for event in fake_beaupy.events if event[0] == "confirm"]
    assert confirm_events == [
        (
            "confirm",
            (
                f"Folder [yellow]{new_dir}[/yellow] doesn't exist, do you want to create one?",
            ),
            {
                "default_is_yes": True,
                "yes_text": "[blue]Yes[/blue]",
                "no_text": "[blue]No[/blue]",
            },
        )
    ]


# ---------------------------------------------------------------------------
# parse_backup_files
# ---------------------------------------------------------------------------
def test_parse_backup_files_output_lines_verbatim(session, monkeypatch):
    session.output.log_path = session.config.log_path
    cat_p1 = StubCategory(count=2, size=2048)
    cat_p2 = StubCategory(count=0, size=0)
    cat_p3 = StubCategory(count=5, size=5000)
    p1 = _profile("P1", categories=[cat_p1])
    p2 = _profile("P2", categories=[cat_p2])
    p3 = _profile("P3", enabled=False, categories=[cat_p3])
    book = _book(p1, p2, p3)
    reports = _spy_reports(monkeypatch, session.output)

    cli.parse_backup_files(session, ["P1", "P2", "P3"], book=book)

    result_line = (
        f"\n{TS}[white]Found [purple bold]2[/purple bold] files/registry sets of "
        "[blue bold]2.00 KB[/blue bold] for [green bold]P1[/green bold].[/white]"
    )
    duplicate_skip = (
        f"\n{TS}[white]Skipped [purple bold]0[/purple bold] files/registry sets of "
        "[blue bold]0 B[/blue bold] for [green bold]P2[/green bold].[/white]"
    )
    assert _reported_strings(reports) == [
        f"\n{TS}[white]Checking up [green bold]P1[/green bold][/white]...",
        result_line,
        f"\n{TS}[white]Skipped [green bold]P2[/green bold][/white]...",
        duplicate_skip,
        duplicate_skip,
        (
            f"\n{TS}[white]Found [purple bold]2[/purple bold] files of "
            "[blue bold]2.00 KB[/blue bold] for [green bold]['P1'][/green bold] "
            "out of [purple bold]3[/purple bold] chosen profiles.[/white]\n\n\n\n\n"
        ),
    ]
    assert cat_p1.calls == 1
    assert cat_p2.calls == 1
    assert cat_p3.calls == 0
    assert p1.backup_count == 2 and p1.backup_size == 2048
    assert p2.backup_count == 0 and p2.backup_size == 0
    assert p3.backup_count == 0
    assert session.total_backup_count == 2
    assert session.total_file_backup_size == 2048
    assert session.output.export_log is False
    assert not session.config.dest_path.exists()  # dry run does not create dest

    log_path = session.config.log_path
    assert log_path.exists()
    log_text = log_path.read_text(encoding="utf-8")
    assert "Found 2 files/registry sets of 2.00 KB for P1." in log_text
    assert "for ['P1'] out of 3 chosen profiles." in log_text
    # Single-string "Skipped ..." lines are dropped by Output.report's default
    # skip-noise filter, so they never reach the log file.
    assert "Skipped" not in log_text


def test_parse_backup_files_real_run_creates_destination(session, monkeypatch):
    session.config.dry_run = False
    session.config.dest_path = session.config.dest_path / "NewDest"
    p1 = _profile("P1", categories=[StubCategory(count=0, size=0)])
    book = _book(p1)
    reports = _spy_reports(monkeypatch, session.output)

    cli.parse_backup_files(session, ["P1"], book=book)

    assert session.config.dest_path.is_dir()
    strings = _reported_strings(reports)
    assert strings[0].startswith(
        f"\n{TS}[white]Skipped [green bold]P1[/green bold]"
    )
    assert strings[-1] == (
        f"\n{TS}[white]Backing up [purple bold]0[/purple bold] files of "
        "[blue bold]0 B[/blue bold] for [green bold][][/green bold] "
        "out of [purple bold]1[/purple bold] chosen profiles.[/white]\n\n\n\n\n"
    )


def test_parse_backup_files_resolves_profiles_from_book(
    session, monkeypatch
):
    profile = _profile("P1", categories=[StubCategory(count=1, size=10)])
    book = _book(profile)
    reports = _spy_reports(monkeypatch, session.output, delegate=False)

    cli.parse_backup_files(session, ["P1"], book=book)

    strings = _reported_strings(reports)
    assert strings[-1] == (
        f"\n{TS}[white]Found [purple bold]1[/purple bold] files of "
        "[blue bold]10.00 B[/blue bold] for [green bold]['P1'][/green bold] "
        "out of [purple bold]1[/purple bold] chosen profiles.[/white]\n\n\n\n\n"
    )
    assert profile.backup_count == 1
    assert profile.backup_size == 10


# ---------------------------------------------------------------------------
# end_dry_run_prompt
# ---------------------------------------------------------------------------
def test_end_dry_run_prompt_confirm_true_resets_and_reruns(session, monkeypatch, fake_beaupy):
    session.config.dry_run = True
    session.config.dest_path = session.config.dest_path / "RerunDest"
    session.total_backup_count = 9
    session.total_file_backup_size = 999
    session.sync_files_to_delete["Old"] = {session.config.dest_path / "old": []}
    cat = StubCategory(count=2, size=512)
    p1 = _profile("P1", categories=[cat])
    p1.backup_count = 7
    p1.backup_size = 77
    p2 = _profile("P2", enabled=False)
    p2.backup_count = 5
    p2.backup_size = 55
    book = _book(p1, p2)
    fake_beaupy.confirm_results = [True]
    reports = _spy_reports(monkeypatch, session.output)

    cli.end_dry_run_prompt(session, book, ["P1"])

    assert session.config.dry_run is False
    assert session.total_backup_count == 2
    assert session.total_file_backup_size == 512
    assert session.sync_files_to_delete == {}
    assert p1.backup_count == 2
    assert p1.backup_size == 512
    assert p2.backup_count == 5
    assert p2.backup_size == 55
    assert cat.calls == 1
    assert session.config.dest_path.is_dir()
    assert fake_beaupy.events == [
        (
            "confirm",
            (
                "End the [purple bold]dry run mode[/purple bold] and confirm the whole backup process?",
            ),
            {
                "yes_text": "[blue]Yes[/blue]",
                "no_text": "[blue]No[/blue]",
                "default_is_yes": True,
            },
        )
    ]
    strings = _reported_strings(reports)
    assert any("Backing up [purple bold]2[/purple bold]" in line for line in strings)
    assert not any("Found" in line for line in strings)


def test_end_dry_run_prompt_confirm_false_leaves_state(session, monkeypatch, fake_beaupy):
    session.config.dry_run = True
    session.config.dest_path = session.config.dest_path / "NoRerunDest"
    session.total_backup_count = 9
    session.total_file_backup_size = 999
    sync_entry = {session.config.dest_path / "old": [session.config.dest_path / "x"]}
    session.sync_files_to_delete["Old"] = sync_entry
    cat = StubCategory(count=2, size=512)
    p1 = _profile("P1", categories=[cat])
    p1.backup_count = 7
    p1.backup_size = 77
    book = _book(p1)
    fake_beaupy.confirm_results = [False]
    reports = _spy_reports(monkeypatch, session.output)

    cli.end_dry_run_prompt(session, book, ["P1"])

    assert session.config.dry_run is True
    assert session.total_backup_count == 9
    assert session.total_file_backup_size == 999
    assert session.sync_files_to_delete == {"Old": sync_entry}
    assert p1.backup_count == 7
    assert p1.backup_size == 77
    assert cat.calls == 0
    assert not hasattr(session, "book")
    assert not session.config.dest_path.exists()
    assert reports == []


# ---------------------------------------------------------------------------
# run_interactive_backup
# ---------------------------------------------------------------------------
def test_run_interactive_backup_real_run_prints_up_to_date(session, monkeypatch, fake_beaupy):
    session.config.dry_run = False
    session.config.dest_path = session.config.dest_path / "RealDest"
    book = _book(_profile("P1", categories=[StubCategory(count=0, size=0)]))
    reports = _spy_reports(monkeypatch, session.output)

    cli.run_interactive_backup(session, book, ["P1"])

    assert session.config.dest_path.is_dir()
    assert _reported_strings(reports)[-1] == (
        "\n[purple bold]Everything is already up-to-date! You're good to go.[/purple bold]"
    )
    assert "Everything is already up-to-date! You're good to go." in _console_text(
        session.output
    )
    assert fake_beaupy.events == []  # no obsolete files -> no confirm prompt


def test_run_interactive_backup_dry_run_no_files_skips_end_prompt(
    session, monkeypatch, fake_beaupy
):
    session.config.dry_run = True
    session.config.dest_path = session.config.dest_path / "DryNoFiles"
    book = _book(_profile("P1", categories=[StubCategory(count=0, size=0)]))
    reports = _spy_reports(monkeypatch, session.output)

    cli.run_interactive_backup(session, book, ["P1"])

    assert session.config.dry_run is True
    assert session.total_backup_count == 0
    assert fake_beaupy.events == []
    assert not session.config.dest_path.exists()
    assert "Everything is already up-to-date!" not in _console_text(session.output)
    assert any("out of [purple bold]1[/purple bold] chosen profiles" in line for line in _reported_strings(reports))


def test_run_interactive_backup_dry_run_with_files_confirms_and_reruns(
    session, monkeypatch, fake_beaupy
):
    session.config.dry_run = True
    session.config.dest_path = session.config.dest_path / "DryThenReal"
    cat = StubCategory(count=3, size=100)
    p1 = _profile("P1", categories=[cat])
    book = _book(p1)
    fake_beaupy.confirm_results = [True]
    reports = _spy_reports(monkeypatch, session.output)

    cli.run_interactive_backup(session, book, ["P1"])

    assert cat.calls == 2
    assert session.config.dry_run is False
    assert session.total_backup_count == 3
    assert session.total_file_backup_size == 100
    assert p1.backup_count == 3
    assert p1.backup_size == 100
    assert session.config.dest_path.is_dir()
    assert len([event for event in fake_beaupy.events if event[0] == "confirm"]) == 1
    strings = _reported_strings(reports)
    assert any("Found [purple bold]3[/purple bold]" in line for line in strings)
    assert any("Backing up [purple bold]3[/purple bold]" in line for line in strings)
    # The dry-run branch was entered before the prompt; the up-to-date message is
    # only emitted when starting in non-dry-run mode.
    assert "Everything is already up-to-date!" not in _console_text(session.output)


def test_run_interactive_backup_dry_run_decline_keeps_sync_and_counts_and_deletes(
    session, monkeypatch, fake_beaupy, tmp_path
):
    session.config.dry_run = True
    session.config.dest_path = session.config.dest_path / "DeclineDry"
    stale_parent = tmp_path / "staleParent"
    stale_file = _write_file(stale_parent / "old.bin", b"old")
    p1 = _profile("P1", categories=[])
    p1.backup_count = 2
    p1.backup_size = 10
    book = _book(p1)

    def fake_parse(session_obj, chosen, book=None):
        session_obj.total_backup_count = 2
        session_obj.total_file_backup_size = 10
        session_obj.sync_files_to_delete = {"P1": {stale_parent: [stale_file]}}
        p1.backup_count = 2
        p1.backup_size = 10

    monkeypatch.setattr(cli, "parse_backup_files", fake_parse)
    # Decline ending dry-run, then decline deleting the obsolete file.
    fake_beaupy.confirm_results = [False, False]
    reports = _spy_reports(monkeypatch, session.output)

    cli.run_interactive_backup(session, book, ["P1"])

    assert session.config.dry_run is True
    assert session.total_backup_count == 2
    assert session.total_file_backup_size == 10
    assert p1.backup_count == 2 and p1.backup_size == 10
    assert session.sync_files_to_delete == {"P1": {stale_parent: [stale_file]}}
    assert stale_file.exists()
    assert [event[0] for event in fake_beaupy.events] == ["confirm", "confirm"]
    assert any("Files listed below doesn't exist in source paths." in line for line in _reported_strings(reports))


# ---------------------------------------------------------------------------
# delete_obsolete_dst_files
# ---------------------------------------------------------------------------
def _write_file(path: Path, content: bytes) -> Path:
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_bytes(content)
    return path


def test_delete_obsolete_dst_files_confirm_yes_deletes_and_reports(
    session, monkeypatch, fake_beaupy, tmp_path
):
    session.output.log_path = session.config.log_path
    parent_a = tmp_path / "parentA"
    file1 = _write_file(parent_a / "a.bin", b"0123456789")  # 10 bytes
    empty_dir = parent_a / "empty_dir"
    empty_dir.mkdir()
    parent_b = tmp_path / "parentB"
    file2 = _write_file(parent_b / "big.bin", b"y" * 2048)
    parent_c = tmp_path / "parentC"
    session.sync_files_to_delete = {
        "P1": {parent_a: [file1, empty_dir], parent_b: [file2]},
        "P2": {parent_c: []},
    }
    size_dir = human_readable_size(empty_dir.stat().st_size)
    size_file1 = human_readable_size(file1.stat().st_size)
    size_file2 = human_readable_size(file2.stat().st_size)
    total_size = file1.stat().st_size + file2.stat().st_size
    total_size_str = human_readable_size(total_size)
    fake_beaupy.confirm_results = [True]
    reports = _spy_reports(monkeypatch, session.output)

    cli.delete_obsolete_dst_files(session)

    assert _reported_strings(reports) == [
        f"\n{TS}[red bold]Files listed below doesn't exist in source paths.[/red bold]",
        f"[white]{TS}[green bold]P1[/green bold] [yellow]{parent_a}:[/yellow][/white]",
        f"  [red]{file1}[/red][blue]({size_file1})[/blue]",
        f"  [red]{empty_dir}[/red][blue]({size_dir})[/blue]",
        f"[white]{TS}[green bold]P1[/green bold] [yellow]{parent_b}:[/yellow][/white]",
        f"  [red]{file2}[/red][blue]({size_file2})[/blue]",
        "\n\n\n\n\n",
        "  [red]Deleting files/dirs from Profile P1[/red]",
        f"    [red]Deleting files/dirs from Profile P1 [yellow]{parent_a}[/yellow][/red]",
        f"    [red][purple]2[/purple] files/dirs of [blue]{size_file1}[/blue] deleted from: [yellow]{parent_a}[/yellow][/red]",
        f"    [red]Deleting files/dirs from Profile P1 [yellow]{parent_b}[/yellow][/red]",
        f"    [red][purple]1[/purple] files/dirs of [blue]{size_file2}[/blue] deleted from: [yellow]{parent_b}[/yellow][/red]",
        f"  [red][purple]3[/purple] files/dirs of [blue]{total_size_str}[/blue] deleted from Profile: P1[/red]",
        f"[bold red][purple bold]3[/purple bold] obsolete files/directories of [blue bold]{total_size_str}[/blue bold] have been removed[/bold red]",
    ]
    assert fake_beaupy.events == [
        (
            "confirm",
            (
                "[white]The files in destination listed above aren't found in the source paths. Do you want to delete them?[/white]",
            ),
            {
                "yes_text": "[blue]Yes[/blue]",
                "no_text": "[blue]No[/blue]",
                "default_is_yes": False,
            },
        )
    ]
    assert not file1.exists()
    assert not empty_dir.exists()
    assert not file2.exists()
    assert parent_a.exists()
    assert parent_b.exists()
    assert session.output.export_log is False
    assert session.config.log_path.exists()  # deletion messages were exported


def test_delete_obsolete_dst_files_confirm_no_keeps_files(
    session, monkeypatch, fake_beaupy, tmp_path
):
    parent = tmp_path / "parentA"
    file1 = _write_file(parent / "a.bin", b"data")
    empty_dir = parent / "empty_dir"
    empty_dir.mkdir()
    session.sync_files_to_delete = {"P1": {parent: [file1, empty_dir]}}
    fake_beaupy.confirm_results = [False]
    reports = _spy_reports(monkeypatch, session.output)

    cli.delete_obsolete_dst_files(session)

    assert _reported_strings(reports) == [
        f"\n{TS}[red bold]Files listed below doesn't exist in source paths.[/red bold]",
        f"[white]{TS}[green bold]P1[/green bold] [yellow]{parent}:[/yellow][/white]",
        f"  [red]{file1}[/red][blue]({human_readable_size(file1.stat().st_size)})[/blue]",
        f"  [red]{empty_dir}[/red][blue]({human_readable_size(empty_dir.stat().st_size)})[/blue]",
    ]
    assert len(fake_beaupy.events) == 1
    assert file1.exists()
    assert empty_dir.exists()
    assert session.output.export_log is False
    assert not session.config.log_path.exists()


def test_delete_obsolete_dst_files_nothing_to_delete_skips_prompt(
    session, monkeypatch, fake_beaupy, tmp_path
):
    session.sync_files_to_delete = {
        "P1": {tmp_path / "parentA": []},
        "P2": {tmp_path / "parentB": []},
    }
    reports = _spy_reports(monkeypatch, session.output)

    cli.delete_obsolete_dst_files(session)

    assert reports == []
    assert fake_beaupy.events == []
    assert not session.output.export_log


# ---------------------------------------------------------------------------
# Interrupt / abort handling
# ---------------------------------------------------------------------------
def test_interrupt_and_abort_exit_helpers(session, monkeypatch):
    reports = _spy_reports(monkeypatch, session.output, delegate=False)

    with pytest.raises(SystemExit) as exc_info:
        cli.keyboard_interrupt_exit(session)
    assert exc_info.value.code == 1
    assert _reported_strings(reports) == ["[red]Interrupt by user[/red]"]

    reports.clear()
    with pytest.raises(SystemExit) as exc_info:
        cli.abort_exit(session)
    assert exc_info.value.code == 1
    assert _reported_strings(reports) == ["[red]Abort by user[/red]"]


def test_prompt_routes_keyboard_interrupt_abort_and_normal(
    session, fake_beaupy, monkeypatch
):
    reports = _spy_reports(monkeypatch, session.output, delegate=False)

    fake_beaupy.select_results = ["ok"]
    assert cli._prompt(session, fake_beaupy.select, ["a"], return_index=True) == "ok"

    fake_beaupy.select_results = [KeyboardInterrupt()]
    with pytest.raises(SystemExit) as exc_info:
        cli._prompt(session, fake_beaupy.select, ["a"])
    assert exc_info.value.code == 1
    assert _reported_strings(reports)[-1] == "[red]Interrupt by user[/red]"

    fake_beaupy.confirm_results = [fake_beaupy.Abort()]
    with pytest.raises(SystemExit) as exc_info:
        cli._prompt(session, fake_beaupy.confirm, "question")
    assert exc_info.value.code == 1
    assert _reported_strings(reports)[-1] == "[red]Abort by user[/red]"


# ---------------------------------------------------------------------------
# program() full flow
# ---------------------------------------------------------------------------
def test_program_full_dry_run_flow(
    session, fake_beaupy, fake_partitions, monkeypatch, tmp_path
):
    fake_partitions.extend(
        [
            _partition("E:\\", "E:\\", "NTFS", "rw,removable"),
            _partition("C:\\", "C:\\", "NTFS", "rw,fixed"),
        ]
    )
    options = _destination_options(tmp_path, ["E:\\"])
    assert options == [
        "[blue]E:\\",
        f"[blue]Current Working Directory([yellow]{tmp_path}\\\\[/yellow])[/blue]",
        "[blue]Custom Path[/blue]",
    ]
    cwd_index = len(options) - 2  # 1
    monkeypatch.setattr(cli, "console_line_count", lambda: 17)
    fake_beaupy.select_results = [1, cwd_index]  # Update, CWD
    fake_beaupy.select_multiple_results = [["P1"]]
    fake_beaupy.confirm_results = [True]  # dry run = yes
    p1 = _profile("P1", categories=[StubCategory(count=0, size=0)])
    p2 = _profile("P2", enabled=False, categories=[])
    book = _book(p1, p2)
    reports = _spy_reports(monkeypatch, session.output)

    cli.program(session, book)

    assert fake_beaupy.Config.raise_on_interrupt is True
    assert fake_beaupy.Config.raise_on_escape is True
    assert session.config.copy_sync is False  # Update
    assert session.config.dest_path == Path(tmp_path, "Profiles")
    assert session.config.dry_run is True
    events = fake_beaupy.events
    assert [event[0] for event in events] == [
        "select",
        "select_multiple",
        "select",
        "confirm",
    ]
    assert events[0] == (
        "select",
        (["Sync", "Update"],),
        {"return_index": True},
    )
    assert events[1] == (
        "select_multiple",
        (["P1"],),
        {
            "tick_character": "■",
            "ticked_indices": [0],
            "minimal_count": 1,
            "pagination": True,
            "page_size": 17,
        },
    )
    assert events[2] == ("select", (options,), {"return_index": True})
    destination = Path(tmp_path, "Profiles")
    assert events[3] == (
        "confirm",
        (
            f"Backing up file in [yellow]{destination}[/yellow]. Do you want to run in [purple bold]dry run mode[/purple bold] first?",
        ),
        {
            "yes_text": "[blue]Yes. I just want to preview the result.[/blue]",
            "no_text": "[blue]No. Back up my files right away.[/blue]",
            "default_is_yes": True,
        },
    )
    assert not destination.exists()
    console = _console_text(session.output)
    for prompt_text in (
        "Select copy mode",
        "Select profile to back up:",
        "Choose the path to store the files:",
    ):
        assert prompt_text in console
    assert "Everything is already up-to-date!" not in console
    strings = _reported_strings(reports)
    assert strings[-1].startswith(f"\n{TS}[white]Found [purple bold]0[/purple bold]")
    assert "out of [purple bold]1[/purple bold] chosen profiles" in strings[-1]


def test_program_full_real_run_prints_up_to_date(
    session, fake_beaupy, fake_partitions, monkeypatch, tmp_path
):
    # No removable drives: [cwd, custom]; cwd index is 0.
    options = _destination_options(tmp_path, [])
    assert options == [
        f"[blue]Current Working Directory([yellow]{tmp_path}\\\\[/yellow])[/blue]",
        "[blue]Custom Path[/blue]",
    ]
    monkeypatch.setattr(cli, "console_line_count", lambda: 17)
    fake_beaupy.select_results = [0, 0]  # Sync, CWD
    fake_beaupy.select_multiple_results = [["P1"]]
    fake_beaupy.confirm_results = [False]  # do not dry run
    p1 = _profile("P1", categories=[StubCategory(count=0, size=0)])
    book = _book(p1)
    _spy_reports(monkeypatch, session.output)

    cli.program(session, book)

    assert session.config.copy_sync is True
    assert session.config.dest_path == Path(tmp_path, "Profiles")
    assert session.config.dry_run is False
    assert session.config.dest_path.is_dir()
    assert [event[0] for event in fake_beaupy.events] == [
        "select",
        "select_multiple",
        "select",
        "confirm",
    ]
    assert fake_beaupy.events[0][1] == (["Sync", "Update"],)
    assert fake_beaupy.events[2][1] == (options,)
    assert "Everything is already up-to-date! You're good to go." in _console_text(
        session.output
    )
    assert len([event for event in fake_beaupy.events if event[0] == "confirm"]) == 1


# ---------------------------------------------------------------------------
# Subprocess: --version has no eager recipe/log import side effects
# ---------------------------------------------------------------------------
def test_module_version_subprocess_has_no_side_effects(tmp_path):
    repo_root = Path(__file__).resolve().parents[1]
    run_cwd = tmp_path / "version_cwd"
    run_cwd.mkdir()
    env = os.environ.copy()
    existing = env.get("PYTHONPATH")
    env["PYTHONPATH"] = (
        str(repo_root) + (os.pathsep + existing if existing else "")
    )

    version = subprocess.run(
        [sys.executable, "-m", "profileBackup", "--version"],
        cwd=run_cwd,
        env=env,
        capture_output=True,
        text=True,
        check=False,
    )
    assert version.returncode == 0
    # Lazy loading: --version must not import recipes or the CLI, and must not
    # create a log file.
    assert version.stdout.splitlines()[-1] == "__main__.py 0.1.46"
    assert "Skipped unfound" not in version.stdout
    assert "Traceback" not in version.stderr
    assert not (run_cwd / "log.yaml").exists()
    assert list(run_cwd.iterdir()) == []

    traced = subprocess.run(
        [sys.executable, "-X", "importtime", "-m", "profileBackup", "--version"],
        cwd=run_cwd,
        env=env,
        capture_output=True,
        text=True,
        check=False,
    )
    assert traced.returncode == 0
    assert traced.stdout.splitlines()[-1] == "__main__.py 0.1.46"
    trace = traced.stderr.lower()
    assert "import time:" in trace
    assert "recipes" not in trace
    assert "profilebackup.cli" not in trace
    assert not (run_cwd / "log.yaml").exists()
