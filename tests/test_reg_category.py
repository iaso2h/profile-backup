"""Tests for profileBackup.reg_category.RegistryCategory and RegExportBuffer."""

from __future__ import annotations

from pathlib import Path

import pytest

from profileBackup.file_category import FileCategory
from profileBackup.reg_category import RegCategory, RegExportBuffer, RegistryCategory

TS = "[5/07 08:03:09]"
REG_HEADER = "Windows Registry Editor Version 5.00"
UTF16_BOM = b"\xff\xfe"


def _key_header(root: str, rel_path: str) -> str:
    return f"\n[{root}\\{rel_path}]"


def _render_reg(lines: list[str], *, remove_empty_header: bool = False) -> str:
    content = "\n".join([REG_HEADER, *lines])
    if not remove_empty_header:
        content += "\n\n"
    return content


def _reg_bytes(text: str) -> bytes:
    return UTF16_BOM + text.replace("\n", "\r\n").encode("utf-16-le")


def _make_category(
    output,
    parent_paths: str,
    *,
    profile: str = "Prof",
    name: str = "Reg",
    recursive: bool = True,
    strip_path_value: bool = True,
    filter_type: str = "exclude",
    filter_pattern=None,
    naming=None,
):
    return RegistryCategory(
        profileName=profile,
        categoryName=name,
        enabled=True,
        recursiveCopy=recursive,
        silentReport=False,
        stripPathValue=strip_path_value,
        parentPaths=parent_paths,
        filterType=filter_type,
        filterPattern=[] if filter_pattern is None else filter_pattern,
        keyPathNamingConvention=naming,
        output=output,
    )


def _dest_dir(session, profile: str = "Prof", name: str = "Reg") -> Path:
    return Path(session.config.dest_path, profile, name)


def _record_reports(monkeypatch, output):
    calls: list[tuple[tuple, dict]] = []
    original = output.report

    def spy(*args, **kwargs):
        calls.append((args, kwargs))
        return original(*args, **kwargs)

    monkeypatch.setattr(output, "report", spy)
    return calls


# ---------------------------------------------------------------------------
# Byte-for-byte .reg export
# ---------------------------------------------------------------------------
def test_exports_three_reg_files_byte_for_byte(session, capturing_output, fake_winreg):
    session.config.dry_run = False
    fake_winreg.add_values(
        "HKEY_CURRENT_USER",
        r"Software\Vendor\Foo",
        [
            ("Name", "hello", fake_winreg.REG_SZ),
            ("Path", r"C:\Users\me\app", fake_winreg.REG_SZ),
            ("", "default", fake_winreg.REG_SZ),
            ("Count", 42, fake_winreg.REG_DWORD),
        ],
    )
    parent_paths = "HKEY_CURRENT_USER/Software/Vendor/Foo"
    category = _make_category(capturing_output, parent_paths)
    buffer: list[str] = []
    category.backup(session, buffer)

    out_dir = _dest_dir(session)
    assert sorted(path.name for path in out_dir.iterdir()) == [
        "Software_Vendor_Foo.reg",
        "Software_Vendor_Foo_Refined.reg",
        "Software_Vendor_Foo_Stripped.reg",
    ]
    top_header = _key_header("HKEY_CURRENT_USER", r"Software\Vendor\Foo")
    standard_lines = [
        top_header,
        '"Name"="hello"',
        '"Path"="C:\\\\Users\\\\me\\\\app"',
        '@="default"',
        '"Count"=dword:0000002a',
    ]
    refined_lines = [
        top_header,
        '"Name"="hello"',
        '@="default"',
        '"Count"=dword:0000002a',
    ]
    stripped_lines = [top_header, '"Path"="C:\\\\Users\\\\me\\\\app"']
    assert (out_dir / "Software_Vendor_Foo.reg").read_bytes() == _reg_bytes(
        _render_reg(standard_lines)
    )
    assert (out_dir / "Software_Vendor_Foo_Refined.reg").read_bytes() == _reg_bytes(
        _render_reg(refined_lines)
    )
    assert (out_dir / "Software_Vendor_Foo_Stripped.reg").read_bytes() == _reg_bytes(
        _render_reg(stripped_lines)
    )
    # Explicit BOM / CRLF checks.
    raw = (out_dir / "Software_Vendor_Foo.reg").read_bytes()
    assert raw.startswith(UTF16_BOM)
    assert b"\r\x00\n\x00" in raw
    assert raw.decode("utf-16").startswith(REG_HEADER + "\r\n\r\n")

    assert buffer == [
        "[white]    Backing up regitry at: [yellow]HKEY_CURRENT_USER\\Software\\Vendor\\Foo[/yellow]",
        f"  {TS}[white]Backing up [purple bold]1[/purple bold] for [green bold]Prof Reg[/green bold] registry sets matched: [yellow]{parent_paths}[/yellow].[/white]",
    ]
    assert category.backup_count == 1
    assert session.total_backup_count == 1
    assert category.backup_size == 0
    assert session.total_file_backup_size == 0


@pytest.mark.parametrize("remove_empty_header", [False, True])
def test_remove_empty_header_matrix(
    session, capturing_output, fake_winreg, remove_empty_header
):
    session.config.dry_run = False
    session.config.remove_empty_header = remove_empty_header
    fake_winreg.add_key("HKEY_CURRENT_USER", r"Software\Matrix")
    fake_winreg.add_values(
        "HKEY_CURRENT_USER",
        r"Software\Matrix",
        [
            ("Normal", "value", fake_winreg.REG_SZ),
            ("PathVal", r"C:\data", fake_winreg.REG_SZ),
        ],
    )
    fake_winreg.add_key("HKEY_CURRENT_USER", r"Software\Matrix\EmptyChild")
    fake_winreg.add_values(
        "HKEY_CURRENT_USER",
        r"Software\Matrix\ValueChild",
        [("KeyVal", "x", fake_winreg.REG_SZ)],
    )
    category = _make_category(capturing_output, "HKEY_CURRENT_USER/Software/Matrix")
    category.backup(session, [])

    top = _key_header("HKEY_CURRENT_USER", r"Software\Matrix")
    empty_child = _key_header("HKEY_CURRENT_USER", r"Software\Matrix\EmptyChild")
    value_child = _key_header("HKEY_CURRENT_USER", r"Software\Matrix\ValueChild")
    path_line = '"PathVal"="C:\\\\data"'

    if not remove_empty_header:
        standard_lines = [
            top,
            '"Normal"="value"',
            path_line,
            empty_child,
            value_child,
            '"KeyVal"="x"',
        ]
        refined_lines = [
            top,
            '"Normal"="value"',
            empty_child,
            value_child,
            '"KeyVal"="x"',
        ]
        stripped_lines = [top, path_line, empty_child, value_child]
    else:
        standard_lines = [
            top,
            '"Normal"="value"',
            path_line,
            value_child,
            '"KeyVal"="x"',
        ]
        refined_lines = [
            top,
            '"Normal"="value"',
            value_child,
            '"KeyVal"="x"',
        ]
        stripped_lines = [top, path_line]

    out_dir = _dest_dir(session)
    assert (out_dir / "Software_Matrix.reg").read_bytes() == _reg_bytes(
        _render_reg(standard_lines, remove_empty_header=remove_empty_header)
    )
    assert (out_dir / "Software_Matrix_Refined.reg").read_bytes() == _reg_bytes(
        _render_reg(refined_lines, remove_empty_header=remove_empty_header)
    )
    assert (out_dir / "Software_Matrix_Stripped.reg").read_bytes() == _reg_bytes(
        _render_reg(stripped_lines, remove_empty_header=remove_empty_header)
    )
    assert category.backup_count == 1


@pytest.mark.parametrize("remove_empty_header", [False, True])
def test_missing_key_matrix(
    session, capturing_output, fake_winreg, monkeypatch, remove_empty_header
):
    session.config.dry_run = False
    session.config.remove_empty_header = remove_empty_header
    fake_winreg.add_key("HKEY_CURRENT_USER", r"Software\MissingLater")
    parent_paths = "HKEY_CURRENT_USER/Software/MissingLater"
    category = _make_category(capturing_output, parent_paths)
    reports = _record_reports(monkeypatch, capturing_output)
    fake_winreg.fail_on_open(
        r"HKEY_CURRENT_USER\Software\MissingLater",
        FileNotFoundError(2, "The system cannot find the file specified."),
    )

    buffer: list[str] = []
    category.backup(session, buffer)

    expected_missing = "[red]    registry path: HKEY_CURRENT_USER\\Software\\MissingLater doesn't exist.[/red]"
    assert buffer == [
        expected_missing,
        "[white]    Backing up regitry at: [yellow]HKEY_CURRENT_USER\\Software\\MissingLater[/yellow]",
        f"  {TS}[white]Backing up [purple bold]1[/purple bold] for [green bold]Prof Reg[/green bold] registry sets matched: [yellow]{parent_paths}[/yellow].[/white]",
    ]
    out_dir = _dest_dir(session)
    if not remove_empty_header:
        # Every buffer started with should_write=True, so all three are header-only.
        header_only = _reg_bytes(_render_reg([]))
        for suffix in ("", "_Refined", "_Stripped"):
            assert (out_dir / f"Software_MissingLater{suffix}.reg").read_bytes() == header_only
        assert reports == []
    else:
        assert out_dir.exists()
        assert list(out_dir.iterdir()) == []
        assert reports == [
            (
                (
                    "[yellow]    no valid keys being saved at: HKEY_CURRENT_USER\\Software\\MissingLater.[/yellow]",
                ),
                {},
            )
        ]
    assert category.backup_count == 1
    assert session.total_backup_count == 1


@pytest.mark.parametrize("remove_empty_header", [False, True])
def test_existing_key_with_no_values_matrix(
    session, capturing_output, fake_winreg, monkeypatch, remove_empty_header
):
    session.config.dry_run = False
    session.config.remove_empty_header = remove_empty_header
    fake_winreg.add_key("HKEY_CURRENT_USER", r"Software\EmptyKey")
    parent_paths = "HKEY_CURRENT_USER/Software/EmptyKey"
    category = _make_category(capturing_output, parent_paths)
    reports = _record_reports(monkeypatch, capturing_output)
    buffer: list[str] = []
    category.backup(session, buffer)

    assert buffer == [
        "[white]    Backing up regitry at: [yellow]HKEY_CURRENT_USER\\Software\\EmptyKey[/yellow]",
        f"  {TS}[white]Backing up [purple bold]1[/purple bold] for [green bold]Prof Reg[/green bold] registry sets matched: [yellow]{parent_paths}[/yellow].[/white]",
    ]
    out_dir = _dest_dir(session)
    if not remove_empty_header:
        header_only = _reg_bytes(
            _render_reg([_key_header("HKEY_CURRENT_USER", r"Software\EmptyKey")])
        )
        for suffix in ("", "_Refined", "_Stripped"):
            assert (out_dir / f"Software_EmptyKey{suffix}.reg").read_bytes() == header_only
        assert reports == []
    else:
        assert out_dir.exists()
        assert list(out_dir.iterdir()) == []
        assert reports == [
            (
                (
                    "[yellow]    no valid keys being saved at: HKEY_CURRENT_USER\\Software\\EmptyKey.[/yellow]",
                ),
                {},
            )
        ]


# ---------------------------------------------------------------------------
# Multiple keyRelPaths and flag carry-over
# ---------------------------------------------------------------------------
def test_multi_keyrelpath_flag_carry_over_remove_empty_header_false(
    session, capturing_output, fake_winreg, monkeypatch
):
    session.config.dry_run = False
    fake_winreg.add_values(
        "HKEY_CURRENT_USER",
        r"Software\A",
        [("ValA", "a", fake_winreg.REG_SZ)],
    )
    fake_winreg.add_key("HKEY_CURRENT_USER", r"Software\B")
    fake_winreg.add_values(
        "HKEY_CURRENT_USER",
        r"Software\C",
        [("ValC", "c", fake_winreg.REG_SZ)],
    )
    parent_paths = "HKEY_CURRENT_USER/Software/[A-C]"
    category = _make_category(capturing_output, parent_paths)
    assert category.key_rel_paths == ["Software\\A", "Software\\B", "Software\\C"]
    reports = _record_reports(monkeypatch, capturing_output)

    buffer: list[str] = []
    category.backup(session, buffer)

    out_dir = _dest_dir(session)
    assert sorted(path.name for path in out_dir.iterdir()) == [
        "Software_A.reg",
        "Software_A_Refined.reg",
        "Software_A_Stripped.reg",
        "Software_C.reg",
        "Software_C_Refined.reg",
    ]

    a_header = _key_header("HKEY_CURRENT_USER", "Software\\A")
    assert (out_dir / "Software_A.reg").read_bytes() == _reg_bytes(
        _render_reg([a_header, '"ValA"="a"'])
    )
    assert (out_dir / "Software_A_Refined.reg").read_bytes() == _reg_bytes(
        _render_reg([a_header, '"ValA"="a"'])
    )
    # Initial should_write=True means A_Stripped is header-only.
    assert (out_dir / "Software_A_Stripped.reg").read_bytes() == _reg_bytes(
        _render_reg([a_header])
    )
    # B's header was buffered but never written; it then carries over into C's files.
    b_header = _key_header("HKEY_CURRENT_USER", "Software\\B")
    c_header = _key_header("HKEY_CURRENT_USER", "Software\\C")
    assert (out_dir / "Software_C.reg").read_bytes() == _reg_bytes(
        _render_reg([b_header, c_header, '"ValC"="c"'])
    )
    assert (out_dir / "Software_C_Refined.reg").read_bytes() == _reg_bytes(
        _render_reg([b_header, c_header, '"ValC"="c"'])
    )
    assert not (out_dir / "Software_C_Stripped.reg").exists()

    assert reports == [
        (
            (
                "[yellow]    no valid keys being saved at: HKEY_CURRENT_USER\\Software\\B.[/yellow]",
            ),
            {},
        )
    ]
    assert buffer == [
        "[white]    Backing up regitry at: [yellow]HKEY_CURRENT_USER\\Software\\A[/yellow]",
        "[white]    Backing up regitry at: [yellow]HKEY_CURRENT_USER\\Software\\B[/yellow]",
        "[white]    Backing up regitry at: [yellow]HKEY_CURRENT_USER\\Software\\C[/yellow]",
        f"  {TS}[white]Backing up [purple bold]3[/purple bold] for [green bold]Prof Reg[/green bold] registry sets matched: [yellow]{parent_paths}[/yellow].[/white]",
    ]
    assert category.backup_count == 3
    assert session.total_backup_count == 3


def test_multi_keyrelpath_deferred_headers_remove_empty_header_true(
    session, capturing_output, fake_winreg, monkeypatch
):
    session.config.dry_run = False
    session.config.remove_empty_header = True
    fake_winreg.add_values(
        "HKEY_CURRENT_USER",
        r"Software\A",
        [("ValA", "a", fake_winreg.REG_SZ)],
    )
    fake_winreg.add_key("HKEY_CURRENT_USER", r"Software\B")
    fake_winreg.add_values(
        "HKEY_CURRENT_USER",
        r"Software\C",
        [("ValC", "c", fake_winreg.REG_SZ)],
    )
    parent_paths = "HKEY_CURRENT_USER/Software/[A-C]"
    category = _make_category(capturing_output, parent_paths)
    reports = _record_reports(monkeypatch, capturing_output)
    category.backup(session, [])

    out_dir = _dest_dir(session)
    # No stripped file because neither A nor C has stripped values.
    assert sorted(path.name for path in out_dir.iterdir()) == [
        "Software_A.reg",
        "Software_A_Refined.reg",
        "Software_C.reg",
        "Software_C_Refined.reg",
    ]
    a_header = _key_header("HKEY_CURRENT_USER", "Software\\A")
    c_header = _key_header("HKEY_CURRENT_USER", "Software\\C")
    assert (out_dir / "Software_A.reg").read_bytes() == _reg_bytes(
        _render_reg([a_header, '"ValA"="a"'], remove_empty_header=True)
    )
    assert (out_dir / "Software_C.reg").read_bytes() == _reg_bytes(
        _render_reg([c_header, '"ValC"="c"'], remove_empty_header=True)
    )
    assert reports == [
        (
            (
                "[yellow]    no valid keys being saved at: HKEY_CURRENT_USER\\Software\\B.[/yellow]",
            ),
            {},
        )
    ]


# ---------------------------------------------------------------------------
# Filtering
# ---------------------------------------------------------------------------
def test_filter_exclude_skips_values_and_subkeys(session, capturing_output, fake_winreg):
    session.config.dry_run = False
    session.config.remove_empty_header = True
    fake_winreg.add_values(
        "HKEY_CURRENT_USER",
        r"Software\Filter",
        [
            ("Keep", "1", fake_winreg.REG_SZ),
            ("Secret", "2", fake_winreg.REG_SZ),
        ],
    )
    fake_winreg.add_values(
        "HKEY_CURRENT_USER",
        r"Software\Filter\SubKeep",
        [("SubVal", "s", fake_winreg.REG_SZ)],
    )
    fake_winreg.add_values(
        "HKEY_CURRENT_USER",
        r"Software\Filter\SubDrop",
        [("DropVal", "d", fake_winreg.REG_SZ)],
    )
    category = _make_category(
        capturing_output,
        "HKEY_CURRENT_USER/Software/Filter",
        filter_type="exclude",
        filter_pattern=[r"\\Secret$", r"\\SubDrop$"],
    )
    assert category.should_skip_key("Software\\Filter\\Keep") is False
    assert category.should_skip_key("Software\\Filter\\Secret") is True
    assert category.should_skip_key("Software\\Filter\\SubKeep") is False
    assert category.should_skip_key("Software\\Filter\\SubDrop") is True

    category.backup(session, [])
    out_dir = _dest_dir(session)
    assert sorted(path.name for path in out_dir.iterdir()) == [
        "Software_Filter.reg",
        "Software_Filter_Refined.reg",
    ]
    top = _key_header("HKEY_CURRENT_USER", "Software\\Filter")
    sub = _key_header("HKEY_CURRENT_USER", "Software\\Filter\\SubKeep")
    expected = _render_reg(
        [top, '"Keep"="1"', sub, '"SubVal"="s"'], remove_empty_header=True
    )
    assert (out_dir / "Software_Filter.reg").read_bytes() == _reg_bytes(expected)
    assert (out_dir / "Software_Filter_Refined.reg").read_bytes() == _reg_bytes(expected)


def test_filter_include_matches_values_and_subkey_paths(
    session, capturing_output, fake_winreg
):
    session.config.dry_run = False
    session.config.remove_empty_header = True
    fake_winreg.add_values(
        "HKEY_CURRENT_USER",
        r"Software\Filter",
        [
            ("Keep", "1", fake_winreg.REG_SZ),
            ("Secret", "2", fake_winreg.REG_SZ),
        ],
    )
    fake_winreg.add_values(
        "HKEY_CURRENT_USER",
        r"Software\Filter\SubKeep",
        [("SubVal", "s", fake_winreg.REG_SZ)],
    )
    fake_winreg.add_values(
        "HKEY_CURRENT_USER",
        r"Software\Filter\SubDrop",
        [("DropVal", "d", fake_winreg.REG_SZ)],
    )
    category = _make_category(
        capturing_output,
        "HKEY_CURRENT_USER/Software/Filter",
        filter_type="include",
        filter_pattern=[r"\\Keep", r"\\SubKeep"],
    )
    category.backup(session, [])
    out_dir = _dest_dir(session)
    top = _key_header("HKEY_CURRENT_USER", "Software\\Filter")
    sub = _key_header("HKEY_CURRENT_USER", "Software\\Filter\\SubKeep")
    expected = _render_reg(
        [top, '"Keep"="1"', sub, '"SubVal"="s"'], remove_empty_header=True
    )
    assert (out_dir / "Software_Filter.reg").read_bytes() == _reg_bytes(expected)
    assert (out_dir / "Software_Filter_Refined.reg").read_bytes() == _reg_bytes(expected)


def test_anchored_include_never_matches_values_characterization(
    session, capturing_output, fake_winreg, monkeypatch
):
    session.config.dry_run = False
    session.config.remove_empty_header = True
    fake_winreg.add_values(
        "HKEY_CURRENT_USER",
        r"Software\Anchored",
        [("Val", "x", fake_winreg.REG_SZ)],
    )
    category = _make_category(
        capturing_output,
        "HKEY_CURRENT_USER/Software/Anchored",
        filter_type="include",
        filter_pattern=[r"^Software\\Anchored$"],
    )
    # The key path itself matches, but values append \Val and subkeys append
    # \Sub, so the anchored pattern skips all of them.
    assert category.should_skip_key("Software\\Anchored") is False
    assert category.should_skip_key("Software\\Anchored\\Val") is True
    assert category.should_skip_key("Software\\Anchored\\Sub") is True

    reports = _record_reports(monkeypatch, capturing_output)
    buffer: list[str] = []
    category.backup(session, buffer)
    out_dir = _dest_dir(session)
    assert out_dir.exists()
    assert list(out_dir.iterdir()) == []
    assert reports == [
        (
            (
                "[yellow]    no valid keys being saved at: HKEY_CURRENT_USER\\Software\\Anchored.[/yellow]",
            ),
            {},
        )
    ]
    assert buffer == [
        "[white]    Backing up regitry at: [yellow]HKEY_CURRENT_USER\\Software\\Anchored[/yellow]",
        f"  {TS}[white]Backing up [purple bold]1[/purple bold] for [green bold]Prof Reg[/green bold] registry sets matched: [yellow]HKEY_CURRENT_USER/Software/Anchored[/yellow].[/white]",
    ]


# ---------------------------------------------------------------------------
# Naming convention, sanitization, recursiveCopy
# ---------------------------------------------------------------------------
def test_default_and_custom_naming_convention_with_sanitization(
    session, capturing_output, fake_winreg
):
    session.config.dry_run = False
    session.config.remove_empty_header = True
    key_rel = r"Software\Vendor\Tool:1"
    fake_winreg.add_values(
        "HKEY_CURRENT_USER", key_rel, [("Val", "x", fake_winreg.REG_SZ)]
    )
    parent_paths = "HKEY_CURRENT_USER/Software/Vendor/Tool:1"

    default_cat = _make_category(capturing_output, parent_paths)
    default_cat.backup(session, [])
    default_dir = _dest_dir(session)
    assert sorted(path.name for path in default_dir.iterdir()) == [
        "Software_Vendor_Tool_1.reg",
        "Software_Vendor_Tool_1_Refined.reg",
    ]

    custom_cat = _make_category(
        capturing_output,
        parent_paths,
        profile="Prof2",
        name="Reg2",
        naming=lambda rel_path: f"custom<{rel_path}>|x",
    )
    custom_cat.backup(session, [])
    custom_dir = _dest_dir(session, "Prof2", "Reg2")
    assert sorted(path.name for path in custom_dir.iterdir()) == [
        "custom_Software_Vendor_Tool_1__x.reg",
        "custom_Software_Vendor_Tool_1__x_Refined.reg",
    ]


def test_naming_convention_exception_is_wrapped(
    session, capturing_output, fake_winreg
):
    session.config.dry_run = False
    fake_winreg.add_values(
        "HKEY_CURRENT_USER",
        r"Software\Naming",
        [("Val", "x", fake_winreg.REG_SZ)],
    )

    def bad_naming(_rel_path):
        raise RuntimeError("bad name")

    category = _make_category(
        capturing_output,
        "HKEY_CURRENT_USER/Software/Naming",
        naming=bad_naming,
    )
    with pytest.raises(RuntimeError) as exc_info:
        category.backup(session, [])
    assert (
        str(exc_info.value)
        == "errors occured when applying naming convention for keyname category Reg under profile Prof."
    )
    assert not session.config.dest_path.exists()


def test_recursive_copy_false_ignores_subkeys(session, capturing_output, fake_winreg):
    session.config.dry_run = False
    session.config.remove_empty_header = True
    fake_winreg.add_values(
        "HKEY_CURRENT_USER",
        r"Software\NoRec",
        [("Top", "v", fake_winreg.REG_SZ)],
    )
    fake_winreg.add_values(
        "HKEY_CURRENT_USER",
        r"Software\NoRec\Child",
        [("Inner", "w", fake_winreg.REG_SZ)],
    )
    category = _make_category(
        capturing_output,
        "HKEY_CURRENT_USER/Software/NoRec",
        recursive=False,
    )
    fake_winreg.clear_calls()
    category.backup(session, [])

    assert fake_winreg.open_key_calls == [
        ("HKEY_CURRENT_USER", "Software\\NoRec")
    ]
    out_dir = _dest_dir(session)
    assert sorted(path.name for path in out_dir.iterdir()) == [
        "Software_NoRec.reg",
        "Software_NoRec_Refined.reg",
    ]
    top = _key_header("HKEY_CURRENT_USER", "Software\\NoRec")
    expected = _render_reg([top, '"Top"="v"'], remove_empty_header=True)
    assert (out_dir / "Software_NoRec.reg").read_bytes() == _reg_bytes(expected)
    assert (out_dir / "Software_NoRec_Refined.reg").read_bytes() == _reg_bytes(expected)


# ---------------------------------------------------------------------------
# Missing / permission errors and dry-run
# ---------------------------------------------------------------------------
@pytest.mark.parametrize("remove_empty_header", [False, True])
def test_permission_denied_branch(
    session, capturing_output, fake_winreg, monkeypatch, remove_empty_header
):
    session.config.dry_run = False
    session.config.remove_empty_header = remove_empty_header
    fake_winreg.add_key("HKEY_CURRENT_USER", r"Software\Perm")
    parent_paths = "HKEY_CURRENT_USER/Software/Perm"
    category = _make_category(capturing_output, parent_paths)
    reports = _record_reports(monkeypatch, capturing_output)
    fake_winreg.fail_on_open(
        r"HKEY_CURRENT_USER\Software\Perm", PermissionError(13, "Access is denied")
    )
    buffer: list[str] = []
    category.backup(session, buffer)

    permission_line = (
        "[red]    permission denied. make sure to run the script as Administrator.[/red]"
    )
    assert buffer == [
        permission_line,
        "[white]    Backing up regitry at: [yellow]HKEY_CURRENT_USER\\Software\\Perm[/yellow]",
        f"  {TS}[white]Backing up [purple bold]1[/purple bold] for [green bold]Prof Reg[/green bold] registry sets matched: [yellow]{parent_paths}[/yellow].[/white]",
    ]
    out_dir = _dest_dir(session)
    if not remove_empty_header:
        header_only = _reg_bytes(_render_reg([]))
        for suffix in ("", "_Refined", "_Stripped"):
            assert (out_dir / f"Software_Perm{suffix}.reg").read_bytes() == header_only
        assert reports == []
    else:
        assert out_dir.exists()
        assert list(out_dir.iterdir()) == []
        assert reports == [
            (
                (
                    "[yellow]    no valid keys being saved at: HKEY_CURRENT_USER\\Software\\Perm.[/yellow]",
                ),
                {},
            )
        ]
    assert category.backup_count == 1


def test_backup_resets_category_counts_between_runs(
    session, capturing_output, fake_winreg
):
    session.config.dry_run = True
    fake_winreg.add_values(
        "HKEY_CURRENT_USER",
        r"Software\Counter",
        [("Val", "x", fake_winreg.REG_SZ)],
    )
    category = _make_category(
        capturing_output, "HKEY_CURRENT_USER/Software/Counter"
    )
    category.backup(session, [])
    assert category.backup_count == 1
    assert category.backup_size == 0

    category.backup_size = 123
    category.backup(session, [])
    assert category.backup_count == 1
    assert category.backup_size == 0
    assert session.total_backup_count == 2


def test_dry_run_makes_no_registry_or_file_writes(
    session, capturing_output, fake_winreg, monkeypatch
):
    session.config.dry_run = True
    session.config.remove_empty_header = False
    fake_winreg.add_values(
        "HKEY_CURRENT_USER",
        r"Software\DryA",
        [("Val", "x", fake_winreg.REG_SZ)],
    )
    fake_winreg.add_values(
        "HKEY_CURRENT_USER",
        r"Software\DryB",
        [("Val", "y", fake_winreg.REG_SZ)],
    )
    parent_paths = r"HKEY_CURRENT_USER/Software/Dry[AB]"
    category = _make_category(capturing_output, parent_paths)
    reports = _record_reports(monkeypatch, capturing_output)
    fake_winreg.clear_calls()

    buffer: list[str] = []
    category.backup(session, buffer)

    assert fake_winreg.open_key_calls == []
    assert fake_winreg.enum_key_calls == 0
    assert fake_winreg.enum_value_calls == 0
    assert not session.config.dest_path.exists()
    assert reports == []
    assert buffer == [
        f"  {TS}[white]Found [purple bold]2[/purple bold] for [green bold]Prof Reg[/green bold] registry sets matched: [yellow]{parent_paths}[/yellow].[/white]"
    ]
    assert category.backup_count == 2
    assert session.total_backup_count == 2
    assert category.backup_size == 0
    assert session.total_file_backup_size == 0


# ---------------------------------------------------------------------------
# RegExportBuffer
# ---------------------------------------------------------------------------
def test_reg_export_buffer_remove_empty_header_false(tmp_path):
    buffer = RegExportBuffer(remove_empty_header=False)
    assert buffer.lines == []
    assert buffer.should_write is True

    header = _key_header("HKEY_CURRENT_USER", "Software\\Foo")
    buffer.add_header(header)
    assert buffer.lines == [header]
    buffer.add_value('"A"="a"')
    assert buffer.should_write is True
    # render() inserts the header into the buffer in place.
    render_probe = RegExportBuffer(remove_empty_header=False)
    render_probe.add_header(header)
    render_probe.add_value('"A"="a"')
    rendered = render_probe.render()
    assert render_probe.lines[0] == REG_HEADER
    assert rendered == _render_reg([header, '"A"="a"'])

    target = tmp_path / "out.reg"
    errors = buffer.write_and_reset(target)
    assert errors == []
    assert target.read_bytes() == _reg_bytes(_render_reg([header, '"A"="a"']))
    assert buffer.lines == []
    assert buffer.should_write is False


def test_reg_export_buffer_deferred_headers_and_reset(tmp_path):
    buffer = RegExportBuffer(remove_empty_header=True)
    assert buffer.lines == []
    assert buffer.should_write is False

    first = _key_header("HKEY_CURRENT_USER", "Software\\First")
    second = _key_header("HKEY_CURRENT_USER", "Software\\Second")
    buffer.add_header(first)
    assert buffer.lines == []
    assert buffer._pending_header == first
    buffer.add_header(second)  # overwrites pending without emitting
    assert buffer.lines == []
    buffer.add_value('"V"="1"')
    assert buffer.lines == [second, '"V"="1"']
    assert buffer.should_write is True
    assert buffer._pending_header is None

    # A header with no value leaves should_write untouched.
    empty = RegExportBuffer(remove_empty_header=True)
    empty.add_header(first)
    assert empty.should_write is False
    assert empty.lines == []

    target = tmp_path / "deferred.reg"
    buffer.write_and_reset(target)
    assert target.read_bytes() == _reg_bytes(
        _render_reg([second, '"V"="1"'], remove_empty_header=True)
    )
    assert buffer.lines == []
    assert buffer.should_write is False
    assert buffer._pending_header is None


def test_reg_export_buffer_write_io_error_wrapping(tmp_path):
    buffer = RegExportBuffer(remove_empty_header=False)
    buffer.add_header(_key_header("HKEY_CURRENT_USER", "Software\\Foo"))
    missing_target = tmp_path / "no_such_dir" / "out.reg"

    with pytest.raises(IOError):
        buffer.write_and_reset(missing_target)
    assert buffer.lines  # untouched when open fails

    errors = buffer.write_and_reset(missing_target, wrap_io_error=True)
    assert errors == [f"[red]    error writing to file: {missing_target}[/red]"]
    assert buffer.lines


def test_reg_category_aliases():
    assert RegCategory is RegistryCategory
    from profileBackup.category import Category
    assert issubclass(RegistryCategory, Category)
    assert not issubclass(RegistryCategory, FileCategory)
    assert RegExportBuffer(remove_empty_header=True).remove_empty_header is True


def test_remove_empty_header_write_flags_follow_session_config(
    session, capturing_output, fake_winreg, monkeypatch, tmp_path
):
    session.config.dry_run = False
    key = r"Software\EmptySnapshot"
    fake_winreg.add_key("HKEY_CURRENT_USER", key)
    parent_paths = "HKEY_CURRENT_USER/Software/EmptySnapshot"
    out_dir = _dest_dir(session)

    # remove_empty_header=False at backup time: header-only files are written
    # because the write flags start True; each contains the (empty) key header
    # like the original implementation.
    session.config.remove_empty_header = False
    category = _make_category(capturing_output, parent_paths)
    reports = _record_reports(monkeypatch, capturing_output)
    category.backup(session, [])
    header_only = _reg_bytes(
        REG_HEADER + "\n\n[HKEY_CURRENT_USER\\Software\\EmptySnapshot]\n\n"
    )
    assert sorted(path.name for path in out_dir.iterdir()) == [
        "Software_EmptySnapshot.reg",
        "Software_EmptySnapshot_Refined.reg",
        "Software_EmptySnapshot_Stripped.reg",
    ]
    for suffix in ("", "_Refined", "_Stripped"):
        assert (out_dir / f"Software_EmptySnapshot{suffix}.reg").read_bytes() == header_only
    assert reports == []

    # remove_empty_header=True at backup time: headers are deferred and the
    # write flags start False, so nothing is written.
    import shutil
    shutil.rmtree(out_dir)
    reports.clear()
    session.config.remove_empty_header = True
    category2 = _make_category(capturing_output, parent_paths)
    category2.backup(session, [])
    assert out_dir.exists()
    assert list(out_dir.iterdir()) == []
    assert reports == [
        (
            (
                "[yellow]    no valid keys being saved at: HKEY_CURRENT_USER\\Software\\EmptySnapshot.[/yellow]",
            ),
            {},
        )
    ]


def test_remove_empty_header_write_flags_snapshot_at_construction(
    session, capturing_output, fake_winreg, monkeypatch, tmp_path
):
    import shutil

    session.config.dry_run = False
    key = r"Software\ToggleSnapshot"
    fake_winreg.add_key("HKEY_CURRENT_USER", key)
    parent_paths = "HKEY_CURRENT_USER/Software/ToggleSnapshot"
    out_dir = _dest_dir(session)

    # Constructed with False, toggled True before backup: the construction-time
    # snapshot keeps the write flags True, so header-only files are written
    # (headers deferred -> REG_HEADER only), like the original implementation.
    session.config.remove_empty_header = False
    category = _make_category(capturing_output, parent_paths)
    session.config.remove_empty_header = True
    reports = _record_reports(monkeypatch, capturing_output)
    category.backup(session, [])
    assert sorted(path.name for path in out_dir.iterdir()) == [
        "Software_ToggleSnapshot.reg",
        "Software_ToggleSnapshot_Refined.reg",
        "Software_ToggleSnapshot_Stripped.reg",
    ]
    for suffix in ("", "_Refined", "_Stripped"):
        assert (out_dir / f"Software_ToggleSnapshot{suffix}.reg").read_bytes() == _reg_bytes(
            REG_HEADER
        )
    assert reports == []

    # Constructed with True, toggled False: write flags stay False, so nothing
    # is written even though headers are now appended eagerly.
    shutil.rmtree(out_dir)
    reports.clear()
    session.config.remove_empty_header = True
    category2 = _make_category(capturing_output, parent_paths)
    session.config.remove_empty_header = False
    category2.backup(session, [])
    assert out_dir.exists()
    assert list(out_dir.iterdir()) == []
    assert reports == [
        (
            (
                "[yellow]    no valid keys being saved at: HKEY_CURRENT_USER\\Software\\ToggleSnapshot.[/yellow]",
            ),
            {},
        )
    ]
