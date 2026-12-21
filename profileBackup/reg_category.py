"""Registry backup category: key parsing, .reg export, and report generation."""

from __future__ import annotations

import os
import re
from collections.abc import Callable
from pathlib import Path
from typing import TYPE_CHECKING, Any, Optional

from . import winreg_utils
from .category import Category, Validated, _SKIP, validate_strip_path_value
from .output import Output
from .reg_format import (
    WINDOWS_REG_ENCODING,
    WINDOWS_REG_HEADER,
    format_reg_value,
    sanitize_reg_filename,
)

if TYPE_CHECKING:
    from .session import BackupSession


def _validate_reg_filter_pattern(obj: "RegistryCategory", val: Any) -> Any:
    if not isinstance(val, list):
        raise ValueError(
            f"list value is expected as the filterPattern parameter for category {obj.category_name} under profile {obj.profile_name}."
        )
    for pattern in val:
        if not isinstance(pattern, str):
            raise ValueError(
                f"string value is expected in the filterPattern list for category {obj.category_name} under profile {obj.profile_name}."
            )
    return [re.compile(pattern) for pattern in val]


def _validate_key_path_naming_convention(obj: "RegistryCategory", val: Any) -> Any:
    if val is not None and not isinstance(val, Callable):
        raise ValueError(
            f"function value is expected as the parentPathsNamingConvention parameter for category {obj.category_name} under profile {obj.profile_name}."
        )
    return val


def _validate_parent_paths(obj: "RegistryCategory", val: Any) -> Any:
    try:
        key_rel_paths, root_key_str = winreg_utils.glob_registry_key_paths(val)
    except Exception as e:
        raise type(e)(
            f"errors occured when parsing recipe for category {obj.category_name} under profile {obj.profile_name}."
        )
    obj.key_rel_paths = key_rel_paths
    obj.root_key_str = root_key_str

    if not obj.key_rel_paths:
        obj.enabled = False
        obj.output.report(
            f"[gray]Skipped unfound registry parent path for {val} for category {obj.category_name} under profile {obj.profile_name}.[/gray]",
            filter_noise=False,
        )
        return _SKIP

    obj.root_key = getattr(winreg_utils.winreg, root_key_str)  # type: ignore[arg-type]
    return val


class RegExportBuffer:
    """Buffer collecting .reg lines with optional deferred subkey headers."""

    def __init__(self, remove_empty_header: bool = False) -> None:
        self.remove_empty_header = remove_empty_header
        self.lines: list[str] = []
        self.should_write: bool = not remove_empty_header
        self._pending_header: str | None = None

    def _resolve_live(self, remove_empty_header: bool | None) -> bool:
        if remove_empty_header is None:
            return self.remove_empty_header
        return bool(remove_empty_header)

    def add_header(self, header: str, *, remove_empty_header: bool | None = None) -> None:
        """Record a key header, appending it now or deferring until the first value."""
        if self._resolve_live(remove_empty_header):
            self._pending_header = header
        else:
            # Immediate headers cancel any header deferred under a previous live mode.
            self._pending_header = None
            self.lines.append(header)

    def add_value(self, line: str, *, remove_empty_header: bool | None = None) -> None:
        """Append a value line, emitting any deferred header immediately before it."""
        live = self._resolve_live(remove_empty_header)
        if live and self._pending_header is not None:
            self.lines.append(self._pending_header)
        self._pending_header = None
        self.lines.append(line)
        self.should_write = True

    def render(self, *, remove_empty_header: bool | None = None) -> str:
        """Render the buffer as .reg file content, prepending the registry header."""
        live = self._resolve_live(remove_empty_header)
        self.lines.insert(0, WINDOWS_REG_HEADER)
        joined_content = "\n".join(self.lines)
        if not live:
            joined_content += "\n\n"
        return joined_content

    def write_and_reset(
        self,
        path: Path,
        *,
        wrap_io_error: bool = False,
        remove_empty_header: bool | None = None,
    ) -> list[str]:
        """Write rendered content to path and reset; optionally return an error line."""
        try:
            with open(path, "w", encoding=WINDOWS_REG_ENCODING) as export_reg_file:
                export_reg_file.write(self.render(remove_empty_header=remove_empty_header))
                self.lines = []
                self.should_write = False
                self._pending_header = None
        except IOError:
            if wrap_io_error:
                return [f"[red]    error writing to file: {path}[/red]"]
            raise
        return []


class RegistryCategory(Category):
    """Backup category exporting matching Windows registry keys to .reg files."""

    strip_path_value = Validated(validate_strip_path_value)
    filter_pattern = Validated(_validate_reg_filter_pattern)
    parent_paths = Validated(_validate_parent_paths)
    key_path_naming_convention = Validated(_validate_key_path_naming_convention)

    def __init__(
        self,
        profileName: str,
        categoryName: str,
        enabled: bool,
        recursiveCopy: bool,
        silentReport: bool,
        stripPathValue: bool,
        parentPaths: str,
        filterType: str,
        filterPattern: list[str] | str | Callable,
        keyPathNamingConvention: Optional[Callable] = None,
        *,
        output: Output | None = None,
    ) -> None:
        self.root_key: Any = None
        self.root_key_str: Optional[str] = None
        self.key_rel_paths: list[str] = []
        self.standard_buffer: RegExportBuffer | None = None
        self.refined_buffer: RegExportBuffer | None = None
        self.stripped_buffer: RegExportBuffer | None = None
        Category.__init__(
            self,
            profileName,
            categoryName,
            enabled,
            output=output,
            recursive_copy=recursiveCopy,
            silent_report=silentReport,
            strip_path_value=stripPathValue,
            filter_type=filterType,
            filter_pattern=filterPattern,
            parent_paths=parentPaths,
            key_path_naming_convention=keyPathNamingConvention,
        )
        if not self.enabled:
            return
        # Like the original, the write flags are snapshotted at construction
        # time; the live session value still drives header deferral at export
        # time. The active config rides on the output sink (attached by
        # BackupSession) so recipe construction sees the run's config.
        config = getattr(self.output, "_backup_config", None)
        snapshot = bool(getattr(config, "remove_empty_header", False)) if config is not None else False
        self.standard_buffer = RegExportBuffer(snapshot)
        self.refined_buffer = RegExportBuffer(snapshot)
        self.stripped_buffer = RegExportBuffer(snapshot)

    def _ensure_buffers(
        self, session: BackupSession
    ) -> tuple[RegExportBuffer, RegExportBuffer, RegExportBuffer]:
        # Buffers are created at construction; this fallback covers categories
        # that were constructed disabled and enabled later.
        if self.standard_buffer is None:
            snapshot = bool(session.config.remove_empty_header)
            self.standard_buffer = RegExportBuffer(snapshot)
        if self.refined_buffer is None:
            self.refined_buffer = RegExportBuffer(bool(session.config.remove_empty_header))
        if self.stripped_buffer is None:
            self.stripped_buffer = RegExportBuffer(bool(session.config.remove_empty_header))
        return self.standard_buffer, self.refined_buffer, self.stripped_buffer

    def should_skip_key(self, full_path: str) -> bool:
        """Return True when full_path is excluded by the configured patterns."""
        if self.filter_type == "exclude":
            for pattern in self.filter_pattern:
                if re.search(pattern, full_path):
                    return True
            return False
        for pattern in self.filter_pattern:
            if re.search(pattern, full_path):
                return False
        return True

    def recursive_export(
        self,
        session: BackupSession,
        current_subkey_path: str,
        key: Any,
    ) -> None:
        """Recursively export values and subkeys into the standard, refined, and stripped buffers."""
        standard, refined, stripped = self._ensure_buffers(session)
        live_remove_empty_header = bool(session.config.remove_empty_header)
        current_subkey_header = f"\n[{self.root_key_str}\\{current_subkey_path}]"
        standard.add_header(
            current_subkey_header, remove_empty_header=live_remove_empty_header
        )
        stripped.add_header(
            current_subkey_header, remove_empty_header=live_remove_empty_header
        )
        refined.add_header(
            current_subkey_header, remove_empty_header=live_remove_empty_header
        )

        try:
            i = 0
            while True:
                try:
                    val_name, val_data, value_type = winreg_utils.winreg.EnumValue(key, i)
                    if self.should_skip_key(f"{current_subkey_path}\\{val_name}"):
                        i += 1
                        continue

                    formatted_value, formatted_value_stripped = format_reg_value(
                        val_name, val_data, value_type
                    )

                    if val_name:
                        if '"' in val_name or "\\" in val_name:
                            val_name = val_name.replace("\\", "\\\\")
                            val_name = val_name.replace('"', '\\"')
                        reg_val_data_line = f'"{val_name}"={formatted_value}'
                    else:
                        reg_val_data_line = f"@={formatted_value}"

                    standard.add_value(
                        reg_val_data_line,
                        remove_empty_header=bool(session.config.remove_empty_header),
                    )
                    if val_data is not None and formatted_value_stripped == "":
                        stripped.add_value(
                            reg_val_data_line,
                            remove_empty_header=bool(session.config.remove_empty_header),
                        )
                    else:
                        refined.add_value(
                            reg_val_data_line,
                            remove_empty_header=bool(session.config.remove_empty_header),
                        )

                    i += 1
                except OSError:
                    break
        except OSError:
            pass

        if self.recursive_copy:
            try:
                j = 0
                while True:
                    try:
                        subkey_name = winreg_utils.winreg.EnumKey(key, j)
                        full_subpath = f"{current_subkey_path}\\{subkey_name}"

                        if not self.should_skip_key(full_subpath):
                            with winreg_utils.winreg.OpenKey(key, subkey_name) as subkey:
                                self.recursive_export(session, full_subpath, subkey)

                        j += 1
                    except OSError:
                        break
            except OSError:
                pass

    def backup(self, session: BackupSession, buffer: list[str]) -> list[str]:
        """Export every matched registry key, appending report lines to buffer."""
        self.backup_count = 0
        self.backup_size = 0
        standard, refined, stripped = self._ensure_buffers(session)

        for key_rel_path in self.key_rel_paths:
            if self.key_path_naming_convention:
                try:
                    reg_name = self.key_path_naming_convention(key_rel_path)
                except Exception as e:
                    raise type(e)(
                        f"errors occured when applying naming convention for keyname category {self.category_name} under profile {self.profile_name}."
                    )
            else:
                reg_name = key_rel_path.replace("\\", "_")
            reg_name = sanitize_reg_filename(reg_name)

            output_file_path = Path(
                session.config.dest_path,  # type: ignore[arg-type]
                self.profile_name,
                self.category_name,
                reg_name + ".reg",
            )
            output_file_refined_path = Path(
                session.config.dest_path,  # type: ignore[arg-type]
                self.profile_name,
                self.category_name,
                reg_name + "_Refined" + ".reg",
            )
            output_file_stripped_path = Path(
                session.config.dest_path,  # type: ignore[arg-type]
                self.profile_name,
                self.category_name,
                reg_name + "_Stripped" + ".reg",
            )
            if not session.config.dry_run:
                os.makedirs(output_file_path.parent, exist_ok=True)
                try:
                    with winreg_utils.winreg.OpenKey(self.root_key, key_rel_path) as key:
                        self.recursive_export(session, key_rel_path, key)
                except FileNotFoundError:
                    buffer.append(
                        fr"[red]    registry path: {self.root_key_str}\{key_rel_path} doesn't exist.[/red]"
                    )
                except PermissionError:
                    buffer.append(
                        "[red]    permission denied. make sure to run the script as Administrator.[/red]"
                    )

                if standard.should_write:
                    buffer.extend(
                        standard.write_and_reset(
                            output_file_path,
                            wrap_io_error=True,
                            remove_empty_header=bool(session.config.remove_empty_header),
                        )
                    )
                else:
                    session.output.report(
                        fr"[yellow]    no valid keys being saved at: {self.root_key_str}\{key_rel_path}.[/yellow]"
                    )

                if refined.should_write:
                    refined.write_and_reset(
                        output_file_refined_path,
                        remove_empty_header=bool(session.config.remove_empty_header),
                    )
                if stripped.should_write:
                    stripped.write_and_reset(
                        output_file_stripped_path,
                        remove_empty_header=bool(session.config.remove_empty_header),
                    )

                buffer.append(
                    r"[white]    {} regitry at: [yellow]{}\{}[/yellow]".format(
                        session.found_message,
                        self.root_key_str,
                        key_rel_path,
                    )
                )

        buffer.append(
            r"  {}[white]{} [purple bold]{}[/purple bold] for [green bold]{} {}[/green bold] registry sets matched: [yellow]{}[/yellow].[/white]".format(
                session.output.timestamp(),
                session.found_message,
                len(self.key_rel_paths),
                self.profile_name,
                self.category_name,
                self.parent_paths,
            )
        )
        count = len(self.key_rel_paths)
        self.backup_count += count
        session.total_backup_count += count

        return buffer


RegCategory = RegistryCategory

__all__ = ["RegistryCategory", "RegCategory", "RegExportBuffer"]
