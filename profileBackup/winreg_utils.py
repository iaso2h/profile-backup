"""Windows registry access helpers (the single winreg boundary for the package)."""

import re
import winreg
from typing import Optional, Tuple

_REGEX_METACHARACTERS = r"^$*+?{}[]\|()-"


def looks_like_regex(s: str) -> bool:
    """Return True when s contains regex metacharacters or fails to compile."""
    try:
        re.compile(s)
        for char in _REGEX_METACHARACTERS:
            if char in s:
                return True
        return False
    except re.error:
        return True


def glob_registry_subkeys(
    components: list[str],
    regex_indexes: list[int],
    parent_key: "winreg.HKEYType",
    component_index: int = 1,
) -> list[str]:
    """Recursively collect subkey paths matching glob/regex components.

    Exact components match case-insensitively; regex components use re.search().
    Returned paths are relative to parent_key and use backslash separators.
    """
    subkey_names: list[str] = []
    component = components[component_index]
    is_regex = component_index in regex_indexes
    component_pat = re.compile(component) if is_regex else None
    is_last_component = component_index == len(components) - 1

    key_idx = 0
    while True:
        try:
            subkey_name = winreg.EnumKey(parent_key, key_idx)

            if (not is_regex and component.upper() == subkey_name.upper()) or (
                is_regex and component_pat.search(subkey_name)  # type: ignore[union-attr]
            ):
                subkey_names.append(subkey_name)

            key_idx += 1
        except OSError:
            if len(subkey_names) == 0:
                return subkey_names

            if is_last_component:
                return subkey_names

            flat_key_rel_paths: list[str] = []
            for subkey_name in subkey_names:
                with winreg.OpenKey(parent_key, subkey_name) as sub_key_parent:
                    deeper_subkey_names = glob_registry_subkeys(
                        components, regex_indexes, sub_key_parent, component_index + 1
                    )
                flat_key_rel_paths.extend(
                    subkey_name + "\\" + deeper_path
                    for deeper_path in deeper_subkey_names
                )
            return flat_key_rel_paths


def glob_registry_key_paths(
    key_path_pattern: str,
) -> Tuple[list[str], Optional[str]]:
    """Resolve a "HKEY/.../component" pattern into relative key paths and root name.

    Components are separated by "/"; literal patterns verify existence with OpenKey.
    Returns ([], None) when a literal key does not exist and ([], root) for an
    unmatched glob pattern.
    """
    if not isinstance(key_path_pattern, str):
        raise ValueError("string value is expected from key path pattern.")
    if key_path_pattern[0] == "\\" or key_path_pattern[0] == "/":
        raise ValueError("the keypath must not start with a backslash.")

    components = key_path_pattern.split("/")
    if len(components) == 1:
        raise ValueError(
            'invalid key path pattern, it must contain at least one key component separated by "/" delimiter.'
        )

    root_key_str = components[0]
    try:
        root_key = getattr(winreg, root_key_str)
    except AttributeError:
        raise ValueError(f'invalid registry hkey "{root_key_str}" for key path pattern.')

    regex_indexes = [
        idx
        for idx, component in enumerate(components)
        if looks_like_regex(component)
    ]

    if len(regex_indexes) == 0:
        key_rel = "\\".join(components[1:])
        try:
            with winreg.OpenKey(root_key, key_rel) as _:
                pass
        except FileNotFoundError:
            return [], None
        return [key_rel], root_key_str
    else:
        return (
            glob_registry_subkeys(
                components=components,
                regex_indexes=regex_indexes,
                parent_key=root_key,
            ),
            root_key_str,
        )


def query_registry_value(key_path_pattern: str, value_name: str) -> Tuple[str, bool]:
    """Query a registry value using the last key matched by key_path_pattern.

    Empty-string value data (and a failed QueryValueEx) is reported as not found.
    """
    val_data = ""
    succeed_chk = False
    key_rel_paths, hkey_str = glob_registry_key_paths(key_path_pattern)
    if not key_rel_paths or not hkey_str:
        return val_data, succeed_chk
    key_rel_path_last = key_rel_paths[-1]
    hkey = getattr(winreg, hkey_str)

    with winreg.OpenKey(hkey, key_rel_path_last) as key:
        try:
            val_data, _ = winreg.QueryValueEx(key, value_name)
        except WindowsError:
            pass

    if val_data != "":
        succeed_chk = True

    return val_data, succeed_chk


regQueryData = query_registry_value

__all__ = [
    "looks_like_regex",
    "glob_registry_subkeys",
    "glob_registry_key_paths",
    "query_registry_value",
    "regQueryData",
]
