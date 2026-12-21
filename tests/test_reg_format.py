"""Tests for profileBackup.reg_format helpers."""

from __future__ import annotations

import json
from pathlib import Path

import pytest

from profileBackup import reg_format
from profileBackup.reg_format import (
    WINDOWS_ANCHOR_START_PAT,
    WINDOWS_ENV_VAR_NAMES,
    WINDOWS_INVALID_PATH_CHARS,
    WINDOWS_REG_ENCODING,
    WINDOWS_REG_HEADER,
    _format_hex_value,
    contains_env_var,
    format_reg_value,
    sanitize_reg_filename,
)

GOLDEN_PATH = Path(__file__).with_name("golden_reg_format.json")
GOLDEN_CASES = json.loads(GOLDEN_PATH.read_text(encoding="utf-8"))["cases"]

_SZ_DATA = {
    "sz_none": None,
    "sz_empty": "",
    "sz_plain": "hello world",
    "sz_drive_anchor": r"C:\Users\Hashub\AppData\Roaming",
    "sz_env_var": r"%APPDATA%\foo",
    "sz_env_var_partial": "%APPDATA%foo",
    "sz_env_var_unknown_substr": "%APP%",
    "sz_forward_slash": "C:/Users/Hashub",
    "sz_quotes_backslash": 'a"b\\c',
    "sz_percent": "100%",
    "sz_unicode": "中文路径",
}
_DWORD_DATA = {
    "dword_none": None,
    "dword_0": 0,
    "dword_1": 1,
    "dword_255": 255,
    "dword_max": 0xFFFFFFFF,
    "dword_mid": 0x12345678,
}
_MULTI_DATA = {
    "multi_none": None,
    "multi_empty_list": [],
    "multi_one_empty": [""],
    "multi_one": ["a"],
    "multi_two": ["a", "b"],
    "multi_three": ["a", "b", "c"],
    "multi_four": ["a", "b", "c", "d"],
    "multi_five": ["a", "b", "c", "d", "e"],
    "multi_long_strings": ["short", "a much longer string here", "third"],
    "multi_unicode": ["中文", "english"],
}
_EXPAND_DATA = {
    "expand_none": None,
    "expand_empty": "",
    "expand_env": r"%APPDATA%\foo",
    "expand_drive": r"C:\foo",
    "expand_fwd_slash": "C:/foo",
    "expand_unc": r"\\UNC\path",
    "expand_plain": "hello world",
    "expand_percent": "100%",
    "expand_quotes": 'a"b',
    "expand_unicode": "中文",
}
_UNKNOWN_DATA = {
    "unknown_none": None,
    "unknown_int": 42,
    "unknown_str": "x",
}


def _decode_hex(formatted: str) -> bytes:
    """Recover the bytes that produced a golden hex: / hex(2): formatted value."""
    body = formatted.split(":", 1)[1].replace("\\\n", "")
    return bytes(int(token, 16) for token in body.split(",") if token != "")


def _data_for_case(case: dict) -> object:
    name = case["name"]
    formatted = case["formatted"]
    if name in _SZ_DATA:
        return _SZ_DATA[name]
    if name in _DWORD_DATA:
        return _DWORD_DATA[name]
    if name in _MULTI_DATA:
        return _MULTI_DATA[name]
    if name in _EXPAND_DATA:
        return _EXPAND_DATA[name]
    if name in _UNKNOWN_DATA:
        return _UNKNOWN_DATA[name]
    if name.startswith("binary_len_"):
        return _decode_hex(formatted)
    if name.startswith("qword_"):
        if name == "qword_none":
            return None
        return int.from_bytes(_decode_hex(formatted), "little")
    if name.startswith("name_len_") and name.endswith("_bin"):
        return _decode_hex(formatted)
    if name.startswith("name_len_") and name.endswith("_expand"):
        return r"%APPDATA%\x"
    if name.startswith("name_escaped_"):
        return _decode_hex(formatted)
    raise AssertionError(f"unhandled golden case: {name}")


def test_golden_reg_format_has_149_cases():
    assert len(GOLDEN_CASES) == 149


@pytest.mark.parametrize("case", GOLDEN_CASES, ids=lambda c: c["name"])
def test_golden_reg_format_case(case, fake_winreg):
    formatted, stripped = format_reg_value(
        case["valName"], _data_for_case(case), case["type"]
    )
    assert formatted == case["formatted"]
    assert stripped == case["stripped"]


def test_reg_format_constants_and_tables():
    assert WINDOWS_REG_HEADER == "Windows Registry Editor Version 5.00"
    assert WINDOWS_REG_ENCODING == "utf-16"
    assert WINDOWS_ANCHOR_START_PAT.pattern == r"^[a-zA-Z]:\\"
    assert WINDOWS_INVALID_PATH_CHARS.pattern == r'[<>:\"/\\|?*]'
    assert WINDOWS_ENV_VAR_NAMES == (
        "%USERPROFILE%",
        "%APPDATA%",
        "%LOCALAPPDATA%",
        "%HOMEPATH%",
        "%TEMP%",
        "%TMP%",
        "%HOMEDRIVE%",
        "%ALLUSERSPROFILE%",
        "%PROGRAMDATA%",
        "%PUBLIC%",
        "%SYSTEMDRIVE%",
        "%SYSTEMROOT%",
        "%WINDIR%",
        "%PROGRAMFILES%",
        "%PROGRAMFILES(X86)%",
        "%COMMONPROGRAMFILES%",
        "%COMMONPROGRAMFILES(X86)%",
    )
    assert len(WINDOWS_ENV_VAR_NAMES) == 17


@pytest.mark.parametrize(
    ("name", "expected"),
    [
        ("plain", "plain"),
        ("", ""),
        ("中文", "中文"),
        ('a<b>c:d"e/f\\g|h?i*j', "a_b_c_d_e_f_g_h_i_j"),
        ("::", "__"),
        ("no-invalid_chars.txt", "no-invalid_chars.txt"),
    ],
)
def test_sanitize_reg_filename(name, expected):
    assert sanitize_reg_filename(name) == expected


@pytest.mark.parametrize(
    ("path", "expected"),
    [
        ("", False),
        ("C:/foo", False),
        ("100%", False),
        ("%", False),
        ("%%", False),
        ("%%%", False),
        ("APP", False),
        ("appdata", False),
        ("%ZZ%", False),
        ("%Z%", False),
        ("qq%zz%qq", False),
        ("%USERPROFILE.bak%", False),
        ("%APPDATA", False),
        ("APPDATA%", False),
        ("%APPDATA%", True),
        ("%APPDATA%/foo", True),
        (r"%APPDATA%\foo", True),
        # Substring false positives from the loose component matching.
        ("%APP%", True),
        ("%AP%", True),
        ("%A%", True),
        ("%P%", True),
        ("%APP%foo", True),
        ("a%b%c", True),
        ("%USER%", True),
        ("%USERPROFILE%.bak", True),
        ("%LOCAL%", True),
        ("%PROGRAM%", True),
        ("%SYS%", True),
        ("%X%", True),
        ("%TEMP%extra", True),
        ("foo%APPDATA%bar", True),
        ("%APPDATA%%USERPROFILE%", True),
        ("%APPDATA%%", False),
        ("%PROGRAMFILES(X86)%", True),
        ("%PROGRAMFILES%", True),
        ("%ALLUSERSPROFILE%", True),
        ("%COMMONPROGRAMFILES(X86)%", True),
        ("%TEMP%", True),
        ("%TMP%", True),
        ("%PUBLIC%", True),
        ("%SYSTEMDRIVE%", True),
        ("%SYSTEMROOT%", True),
        ("%WINDIR%", True),
        ("%PROGRAMDATA%", True),
        ("%HOMEDRIVE%", True),
        ("%HOMEPATH%", True),
        ("%LOCALAPPDATA%", True),
        (r"C:\Users\%APPDATA%\x", True),
        (r"C:%TEMP%x", True),
        ("%programfiles(x86)%", True),
        ("%public%", True),
    ],
)
def test_contains_env_var_false_positives(path, expected):
    assert contains_env_var(path) is expected


# ---------------------------------------------------------------------------
# Hand-written wrap edge cases
# ---------------------------------------------------------------------------
def test_wrap_exactly_25_bytes_short_name():
    data = bytes(range(25))
    expected = (
        "hex:00,01,02,03,04,05,06,07,08,09,0a,0b,0c,0d,0e,0f,10,11,12,13,14,15,16,"
        "\\\n  17,18"
    )
    formatted, stripped = format_reg_value("v", data, 3)
    assert formatted == expected
    assert stripped == expected


def test_wrap_exactly_25_bytes_on_continuation_line_with_long_name():
    # A 70-char name pushes the first line over the 79-byte threshold, so only
    # one byte is emitted before the break; the remaining 25 bytes fit exactly
    # on the continuation line.
    name = "A" * 70
    data = bytes(range(26))
    expected = (
        "hex:00,\\\n  01,02,03,04,05,06,07,08,09,0a,0b,0c,0d,0e,0f,10,11,12,13,"
        "14,15,16,17,18,19"
    )
    formatted, stripped = format_reg_value(name, data, 3)
    assert formatted == expected
    assert stripped == expected


def test_wrap_first_line_is_last_line():
    formatted, stripped = format_reg_value("v", "a", 2)
    assert formatted == "hex(2):61,00,00,00"
    assert stripped == formatted

    multi_formatted, multi_stripped = format_reg_value("v", ["a"], 7)
    assert multi_formatted == "hex(7):61,00,00,00,00,00"
    assert multi_stripped == multi_formatted

    binary_formatted, _ = format_reg_value("v", b"\x01\x02", 3)
    assert binary_formatted == "hex:01,02"


def test_wrap_77_char_break_in_trailing_zeros():
    # 23 UTF-16 chars -> 46 bytes; 22 bytes on the first line, 24 bytes on the
    # second line reach column 74 (77 including the trailing comma), so the
    # two trailing zero bytes wrap with a backslash inside the last line.
    expected = (
        "hex(2):61,00,61,00,61,00,61,00,61,00,61,00,61,00,61,00,61,00,61,00,61,00,"
        "\\\n  61,00,61,00,61,00,61,00,61,00,61,00,61,00,61,00,61,00,61,00,61,00,61,00,"
        "00,\\\n  00"
    )
    formatted, stripped = format_reg_value("v", "a" * 23, 2)
    assert formatted == expected
    assert stripped == expected


@pytest.mark.parametrize(
    ("name_length", "expected"),
    [
        (66, "hex:00,01,\\\n  02"),
        (68, "hex:00,\\\n  01,02"),
        (69, "hex:00,\\\n  01,02"),
        # 70 and 71 make first-line overhead >= 79: the explicit threshold branch
        # keeps one byte on the first line instead of none.
        (70, "hex:00,\\\n  01,02"),
        (71, "hex:00,\\\n  01,02"),
    ],
)
def test_wrap_long_value_names_crossing_79_threshold(name_length, expected):
    formatted, stripped = format_reg_value(
        "A" * name_length, bytes([0, 1, 2]), 3
    )
    assert formatted == expected
    assert stripped == expected


def test_format_hex_value_helper_matches_format_reg_value():
    formatted, _ = format_reg_value("v", bytes(range(30)), 3)
    assert (
        _format_hex_value(
            [f"{byte:02x}" for byte in range(30)],
            value_name="v",
            hex_prefix="hex:",
            trailing_zero_count=0,
        )
        == formatted
    )


def test_expand_sz_stripped_double_backslash_component_quirk():
    formatted, stripped = format_reg_value("v", r"%APPDATA%\\foo", 2)
    assert stripped == ""
    assert formatted.startswith("hex(2):")

    unc_formatted, unc_stripped = format_reg_value("v", r"\\UNC\path", 2)
    assert unc_stripped == unc_formatted
    assert unc_formatted.startswith("hex(2):")

    forward_formatted, forward_stripped = format_reg_value("v", "C:/foo", 2)
    assert forward_stripped == forward_formatted
