"""Tests for profileBackup.winreg_utils using the in-memory fake registry."""

from __future__ import annotations

import re

import pytest

from profileBackup import winreg_utils


@pytest.fixture
def standard_registry(fake_winreg):
    fake = fake_winreg
    fake.add_values(
        "HKEY_CURRENT_USER",
        r"Software\Vendor\App",
        [
            ("InstallDir", r"C:\Vendor\App", fake.REG_SZ),
            ("Version", "1.2", fake.REG_SZ),
        ],
    )
    fake.add_key("HKEY_CURRENT_USER", r"Software\Vendor\Other")
    fake.add_key("HKEY_CURRENT_USER", r"Software\Autodesk\AutoCAD\R24.3\ACAD-7101:409")
    fake.add_key("HKEY_CURRENT_USER", r"Software\Autodesk\AutoCAD\R24.3\ACAD-7101:804")
    fake.add_key("HKEY_CURRENT_USER", r"Software\Autodesk\AutoCAD\R24.3\Other")
    fake.add_key("HKEY_CURRENT_USER", r"Software\Autodesk\AutoCAD\R24.2\ACAD-7101:409")
    fake.add_key("HKEY_CURRENT_USER", r"Software\Microsoft\Office\9.0")
    fake.add_key("HKEY_CURRENT_USER", r"Software\Microsoft\Office\9.0.1")
    fake.add_key("HKEY_CURRENT_USER", r"Software\Microsoft\TabletTip\1.7")
    fake.add_key("HKEY_CURRENT_USER", r"Software\Microsoft\VBA\7.1")
    fake.add_key("HKEY_LOCAL_MACHINE", r"SOFTWARE\SolidWorks\SOLIDWORKS 2024\Setup")
    return fake


@pytest.mark.parametrize(
    ("text", "expected"),
    [
        ("", False),
        ("Software", False),
        ("R24.3", False),  # '.' is not in the metacharacter list
        ("a.b", False),
        ("AutoCAD", False),
        ("a b", False),
        ("foo_bar", False),
        ("100%", False),
        ("中文", False),
        ("ACAD-7101:409", True),  # '-' is treated as regex syntax
        ("foo-", True),
        (".*", True),
        ("^foo$", True),
        ("a|b", True),
        ("a+b", True),
        ("a?b", True),
        ("a{1}", True),
        ("a[0-9]", True),
        ("(a)", True),
        (r"\d+", True),
        ("-", True),
        ("[unclosed", True),  # compile failure is reported as regex-like
        ("(", True),
        ("*", True),
        (")", True),
    ],
)
def test_looks_like_regex_table(text, expected):
    assert winreg_utils.looks_like_regex(text) is expected


@pytest.mark.parametrize(
    ("pattern", "expected_paths", "expected_root"),
    [
        (
            "HKEY_CURRENT_USER/Software/Vendor/App",
            ["Software\\Vendor\\App"],
            "HKEY_CURRENT_USER",
        ),
        (
            # Literal paths keep the caller's casing in the returned path.
            "HKEY_CURRENT_USER/software/VENDOR/app",
            ["software\\VENDOR\\app"],
            "HKEY_CURRENT_USER",
        ),
        (
            # Regex components return actual registry casing and enumerate in order.
            r"HKEY_CURRENT_USER/Software/Autodesk/AutoCAD/R[0-9.]+/ACAD-[0-9]+:[0-9]+",
            [
                "Software\\Autodesk\\AutoCAD\\R24.3\\ACAD-7101:409",
                "Software\\Autodesk\\AutoCAD\\R24.3\\ACAD-7101:804",
                "Software\\Autodesk\\AutoCAD\\R24.2\\ACAD-7101:409",
            ],
            "HKEY_CURRENT_USER",
        ),
        (
            r"HKEY_CURRENT_USER/Software/Autodesk/AutoCAD/R[0-9.]+/ACAD-7101:804",
            ["Software\\Autodesk\\AutoCAD\\R24.3\\ACAD-7101:804"],
            "HKEY_CURRENT_USER",
        ),
        (
            # Parent-relative regexes are anchored with ^...$ and matched via re.search.
            r"HKEY_CURRENT_USER/Software/Microsoft/.*/^[0-9.]{3}$",
            [
                "Software\\Microsoft\\Office\\9.0",
                "Software\\Microsoft\\TabletTip\\1.7",
                "Software\\Microsoft\\VBA\\7.1",
            ],
            "HKEY_CURRENT_USER",
        ),
        (
            r"HKEY_CURRENT_USER/Software/.*",
            ["Software\\Vendor", "Software\\Autodesk", "Software\\Microsoft"],
            "HKEY_CURRENT_USER",
        ),
        (
            "HKEY_LOCAL_MACHINE/SOFTWARE/SolidWorks/SOLIDWORKS 2024/Setup",
            ["SOFTWARE\\SolidWorks\\SOLIDWORKS 2024\\Setup"],
            "HKEY_LOCAL_MACHINE",
        ),
        (
            # Trailing slash quirk: the literal path keeps the trailing separator.
            "HKEY_CURRENT_USER/Software/Vendor/App/",
            ["Software\\Vendor\\App\\"],
            "HKEY_CURRENT_USER",
        ),
        (
            # Missing literal key: root is discarded.
            "HKEY_CURRENT_USER/Software/Vendor/Missing",
            [],
            None,
        ),
        (
            # Unmatched glob pattern: root is kept.
            "HKEY_CURRENT_USER/Software/Vendor/N[0-9]+",
            [],
            "HKEY_CURRENT_USER",
        ),
        (
            "HKEY_CURRENT_USER/Software/Vendor/App/Missing*",
            [],
            "HKEY_CURRENT_USER",
        ),
    ],
)
def test_glob_registry_key_paths(
    standard_registry, pattern, expected_paths, expected_root
):
    paths, root = winreg_utils.glob_registry_key_paths(pattern)
    assert paths == expected_paths
    assert root == expected_root


@pytest.mark.parametrize(
    ("pattern", "exc_type", "message"),
    [
        (123, ValueError, "string value is expected from key path pattern."),
        ("", IndexError, "string index out of range"),
        (
            "\\HKEY_CURRENT_USER/Software",
            ValueError,
            "the keypath must not start with a backslash.",
        ),
        (
            "/HKEY_CURRENT_USER/Software",
            ValueError,
            "the keypath must not start with a backslash.",
        ),
        (
            "HKEY_CURRENT_USER",
            ValueError,
            'invalid key path pattern, it must contain at least one key component separated by "/" delimiter.',
        ),
        (
            "INVALID_KEY/Software",
            ValueError,
            'invalid registry hkey "INVALID_KEY" for key path pattern.',
        ),
        (
            r"HKEY_.*_USER/Software",
            ValueError,
            'invalid registry hkey "HKEY_.*_USER" for key path pattern.',
        ),
        (
            "hkey_current_user/Software",
            ValueError,
            'invalid registry hkey "hkey_current_user" for key path pattern.',
        ),
    ],
)
def test_glob_registry_key_paths_error_messages(
    standard_registry, pattern, exc_type, message
):
    with pytest.raises(exc_type) as exc_info:
        winreg_utils.glob_registry_key_paths(pattern)
    assert str(exc_info.value) == message


def test_glob_registry_key_paths_invalid_regex_component(standard_registry):
    with pytest.raises(re.error):
        winreg_utils.glob_registry_key_paths("HKEY_CURRENT_USER/[bad")


def test_glob_registry_key_paths_propagates_permission_error(
    standard_registry, fake_winreg
):
    fake_winreg.fail_on_open(
        "HKEY_CURRENT_USER\\Software\\Vendor\\App",
        PermissionError(13, "Access is denied"),
    )
    with pytest.raises(PermissionError):
        winreg_utils.glob_registry_key_paths("HKEY_CURRENT_USER/Software/Vendor/App")


def test_glob_registry_subkeys_direct(standard_registry, fake_winreg):
    root = fake_winreg.HKEY_CURRENT_USER
    assert winreg_utils.glob_registry_subkeys(
        ["HKEY_CURRENT_USER", "Software", "Vendor"],
        [],
        parent_key=root,
        component_index=1,
    ) == ["Software\\Vendor"]
    assert winreg_utils.glob_registry_subkeys(
        ["HKEY_CURRENT_USER", "S.*", "Vendor"],
        [1],
        parent_key=root,
        component_index=1,
    ) == ["Software\\Vendor"]
    assert (
        winreg_utils.glob_registry_subkeys(
            ["HKEY_CURRENT_USER", "Software", "Nope"],
            [],
            parent_key=root,
            component_index=1,
        )
        == []
    )


def test_query_registry_value(fake_winreg):
    fake = fake_winreg
    fake.add_values(
        "HKEY_CURRENT_USER",
        r"Software\Vendor\App",
        [
            ("InstallDir", r"C:\Vendor\App", fake.REG_SZ),
            ("Empty", "", fake.REG_SZ),
            ("OnlyFirst", "first", fake.REG_SZ),
            ("", "default data", fake.REG_SZ),
        ],
    )
    fake.add_values(
        "HKEY_CURRENT_USER",
        r"Software\Vendor\App2",
        [
            ("InstallDir", "second", fake.REG_SZ),
            ("OnlySecond", "second-only", fake.REG_SZ),
        ],
    )

    assert winreg_utils.query_registry_value(
        "HKEY_CURRENT_USER/Software/Vendor/App", "InstallDir"
    ) == (r"C:\Vendor\App", True)
    # Value names are case-insensitive in the fake (and real) registry.
    assert winreg_utils.query_registry_value(
        "HKEY_CURRENT_USER/Software/Vendor/App", "installdir"
    ) == (r"C:\Vendor\App", True)
    # Empty-string data is reported as not found.
    assert winreg_utils.query_registry_value(
        "HKEY_CURRENT_USER/Software/Vendor/App", "Empty"
    ) == ("", False)
    # Missing value name.
    assert winreg_utils.query_registry_value(
        "HKEY_CURRENT_USER/Software/Vendor/App", "Nope"
    ) == ("", False)
    # Default value (empty name) can be queried.
    assert winreg_utils.query_registry_value(
        "HKEY_CURRENT_USER/Software/Vendor/App", ""
    ) == ("default data", True)
    # Missing literal key returns not found after glob validation only (no second open).
    fake.clear_calls()
    assert winreg_utils.query_registry_value(
        "HKEY_CURRENT_USER/Software/Vendor/Missing", "InstallDir"
    ) == ("", False)
    assert fake.open_key_calls == [
        ("HKEY_CURRENT_USER", "Software\\Vendor\\Missing")
    ]
    # Unmatched glob returns not found.
    assert winreg_utils.query_registry_value(
        "HKEY_CURRENT_USER/Software/Vendor/Missing[0-9]+", "InstallDir"
    ) == ("", False)


def test_query_registry_value_last_match_only_quirk(fake_winreg):
    fake = fake_winreg
    fake.add_values(
        "HKEY_CURRENT_USER",
        r"Software\Vendor\App",
        [
            ("InstallDir", "first", fake.REG_SZ),
            ("OnlyFirst", "present", fake.REG_SZ),
        ],
    )
    fake.add_values(
        "HKEY_CURRENT_USER",
        r"Software\Vendor\App2",
        [("InstallDir", "second", fake.REG_SZ)],
    )

    pattern = r"HKEY_CURRENT_USER/Software/Vendor/App[0-9]*"
    assert winreg_utils.query_registry_value(pattern, "InstallDir") == (
        "second",
        True,
    )
    # Only the last matched key is consulted, so a value only on the first is lost.
    assert winreg_utils.query_registry_value(pattern, "OnlyFirst") == ("", False)


def test_query_registry_value_catches_windows_error(fake_winreg):
    fake = fake_winreg
    fake.add_values(
        "HKEY_CURRENT_USER",
        r"Software\Vendor\App",
        [("InstallDir", "value", fake.REG_SZ)],
    )
    fake.fail_on_query(
        "HKEY_CURRENT_USER\\Software\\Vendor\\App", "InstallDir", OSError("boom")
    )
    assert winreg_utils.query_registry_value(
        "HKEY_CURRENT_USER/Software/Vendor/App", "InstallDir"
    ) == ("", False)


def test_reg_query_data_alias():
    assert winreg_utils.regQueryData is winreg_utils.query_registry_value
