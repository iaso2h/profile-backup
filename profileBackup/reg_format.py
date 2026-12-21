"""Pure formatting helpers for Windows .reg export content."""

import re
import winreg
from typing import Any

WINDOWS_ENV_VAR_NAMES: tuple[str, ...] = (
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

WINDOWS_ANCHOR_START_PAT = re.compile(r"^[a-zA-Z]:\\")
WINDOWS_REG_HEADER = "Windows Registry Editor Version 5.00"
WINDOWS_INVALID_PATH_CHARS = re.compile(r'[<>:\"/\\|?*]')
WINDOWS_REG_ENCODING = "utf-16"


def contains_env_var(path: str) -> bool:
    """Return True when path contains a Windows env-var name (loose substring match)."""
    if path == "":
        return False

    percent_char_count = path.count("%")
    if percent_char_count == 0:
        return False
    elif percent_char_count % 2 == 1:
        return False

    for component in path.split("%"):
        if component == "":
            continue

        component_upper = component.upper()
        for env_var in WINDOWS_ENV_VAR_NAMES:
            if component_upper == env_var.upper() or component_upper in env_var:
                return True

    return False


def sanitize_reg_filename(name: str) -> str:
    """Replace characters invalid in Windows file names with '_'."""
    return WINDOWS_INVALID_PATH_CHARS.sub("_", name)


def _format_hex_value(
    byte_strs: list[str],
    *,
    value_name: str,
    hex_prefix: str,
    trailing_zero_count: int,
) -> str:
    """Format hex byte strings with .reg line wrapping and trailing-zero layout."""
    wrap_count = 81
    bytes_per_line = 25
    first_line_bytes = len(f'"{value_name}"={hex_prefix},') + 1
    if first_line_bytes < 79:
        first_line_bytes_to_fill = (wrap_count - first_line_bytes) // 3
    else:
        first_line_bytes_to_fill = 1

    # Initialize the first line
    data_val_formatted = hex_prefix
    # Concatenate the hex strings to fill up the first line
    data_val_formatted += ",".join(byte_strs[:first_line_bytes_to_fill])
    # In case the first line is also the last line, no need to add a trailing comma
    if first_line_bytes_to_fill >= len(byte_strs):
        pass
    else:
        data_val_formatted += ",\\\n"

    # Concatenate the rest
    last_line_length = 0
    for idx in range(first_line_bytes_to_fill, len(byte_strs), bytes_per_line):
        if idx + bytes_per_line > len(byte_strs):
            last_line = "  " + ",".join(byte_strs[idx:idx + bytes_per_line])
            if trailing_zero_count > 0:
                last_line += ","
            data_val_formatted += last_line
            last_line_length = len(last_line)
        elif idx + bytes_per_line == len(byte_strs):
            last_line = "  " + ",".join(byte_strs[idx:idx + bytes_per_line])
            if trailing_zero_count > 0:
                last_line += ",\\\n"
            data_val_formatted += last_line
            last_line_length = 0
        else:
            data_val_formatted += (
                "  " + ",".join(byte_strs[idx:idx + bytes_per_line]) + ",\\\n"
            )

    # Add trailing strings
    if trailing_zero_count > 0:
        diff = (77 - last_line_length) // 3
        if trailing_zero_count >= diff:
            last_line_break_chk = False
            trailing_str = ""
            for idx in range(trailing_zero_count):
                # When to add line break
                if last_line_length == 77 and not last_line_break_chk:
                    last_line_break_chk = True
                    trailing_str += "\\\n  "

                if idx != trailing_zero_count - 1:
                    trailing_str += "00,"
                else:
                    trailing_str += "00"

                if not last_line_break_chk:
                    last_line_length += 3
        else:
            # Deal with the case where the first line might be the last line
            if first_line_bytes_to_fill >= len(byte_strs):
                trailing_str = "," + ",".join(
                    ["00" for _ in range(trailing_zero_count)]
                )
            else:
                leading_space = "  " if last_line_length == 0 else ""
                trailing_str = leading_space + ",".join(
                    ["00" for _ in range(trailing_zero_count)]
                )

        data_val_formatted = data_val_formatted + trailing_str

    return data_val_formatted


def format_reg_value(val_name: str, data_val: Any, data_type: int) -> tuple[str, str]:
    """Format a registry value as .reg text plus its path-stripped variant.

    For REG_SZ/REG_EXPAND_SZ values that look like anchored or env-var paths,
    the stripped variant is ""; all other types return the formatted string twice.
    """
    match data_type:
        case winreg.REG_SZ:
            if data_val is None:
                data_val_formatted = '""'
                data_val_stripped = data_val_formatted
            else:
                data_val_formatted = '"{}"'.format(
                    data_val.replace("\\", "\\\\").replace('"', '\\"')
                )
                if WINDOWS_ANCHOR_START_PAT.search(data_val) or contains_env_var(data_val):
                    data_val_stripped = ""
                else:
                    data_val_stripped = data_val_formatted

            return data_val_formatted, data_val_stripped
        case winreg.REG_DWORD:
            if data_val is None:
                data_val_formatted = "dword:00000000"
            else:
                data_val_formatted = f"dword:{data_val:08x}"

            return data_val_formatted, data_val_formatted
        case winreg.REG_BINARY:
            if data_val is None:
                data_val_formatted = "hex:"
            else:
                hex_byte_strs = [f"{byte:02x}" for byte in data_val]
                data_val_formatted = _format_hex_value(
                    hex_byte_strs,
                    value_name=val_name,
                    hex_prefix="hex:",
                    trailing_zero_count=0,
                )

            return data_val_formatted, data_val_formatted
        case winreg.REG_MULTI_SZ:
            if data_val is None:
                data_val_formatted = "hex(7):00,00"
            else:
                hex_byte_strs = []
                for s in data_val:
                    # Encode each character as UTF-16LE (2 bytes)
                    for c in s:
                        utf16_bytes = c.encode("utf-16le")
                        hex_byte_strs.extend(f"{byte:02x}" for byte in utf16_bytes)
                    if len(data_val) > 1:
                        # Add trailing zeros for each string to represent the end of the string list
                        hex_byte_strs.append("00")
                        hex_byte_strs.append("00")
                data_val_formatted = _format_hex_value(
                    hex_byte_strs,
                    value_name=val_name,
                    hex_prefix="hex(7):",
                    trailing_zero_count=4 - (len(data_val) - 1) * 2,
                )

            return data_val_formatted, data_val_formatted
        case winreg.REG_EXPAND_SZ:
            if data_val is None:
                data_val_formatted = "hex(2):"
                data_val_stripped = data_val_formatted
            elif data_val == "":
                data_val_formatted = "hex(2):00,00"
                data_val_stripped = data_val_formatted
            else:
                utf16_bytes = data_val.encode("utf-16le")
                hex_byte_strs = []
                for i in range(0, len(utf16_bytes), 2):
                    hex_byte_strs.append(f"{utf16_bytes[i]:02x}")
                    hex_byte_strs.append(f"{utf16_bytes[i + 1]:02x}")
                data_val_formatted = _format_hex_value(
                    hex_byte_strs,
                    value_name=val_name,
                    hex_prefix="hex(2):",
                    trailing_zero_count=2,
                )

                # Get data value stripped
                if "\\" in str(data_val):
                    path_components = str(data_val).split("\\\\")
                    if WINDOWS_ANCHOR_START_PAT.search(data_val) or contains_env_var(
                        path_components[0]
                    ):
                        data_val_stripped = ""
                    else:
                        data_val_stripped = data_val_formatted
                else:
                    data_val_stripped = data_val_formatted

            return data_val_formatted, data_val_stripped
        case winreg.REG_QWORD:
            if data_val is None:
                data_val_formatted = "hex(b):00,00,00,00,00,00,00,00"
            else:
                # Convert QWORD to 8-byte little-endian representation
                qword_bytes = data_val.to_bytes(8, byteorder="little", signed=False)
                hex_byte_strs = [f"{byte:02x}" for byte in qword_bytes]

                data_val_formatted = _format_hex_value(
                    hex_byte_strs,
                    value_name=val_name,
                    hex_prefix="hex(b):",
                    trailing_zero_count=0,
                )

            return data_val_formatted, data_val_formatted
        case _:
            if data_val is None:
                data_val_formatted = "hex(0):"
            else:
                data_val_formatted = f'"{data_val}"'

            return data_val_formatted, data_val_formatted


__all__ = [
    "WINDOWS_ENV_VAR_NAMES",
    "WINDOWS_ANCHOR_START_PAT",
    "WINDOWS_REG_HEADER",
    "WINDOWS_REG_ENCODING",
    "WINDOWS_INVALID_PATH_CHARS",
    "contains_env_var",
    "sanitize_reg_filename",
    "format_reg_value",
]
