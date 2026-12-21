"""File backup category: path validation, copying, filtering, and sync scans."""

from __future__ import annotations

import os
import shutil
from collections.abc import Callable, Iterator
from pathlib import Path
from types import GeneratorType
from typing import TYPE_CHECKING, Any

from .category import Category, Validated, _SKIP
from .output import Output, human_readable_size

if TYPE_CHECKING:
    from .session import BackupSession


def _entry_is_dir(entry: os.DirEntry) -> bool:
    try:
        return entry.is_dir()
    except OSError:
        return False


_SYSTEM_USER_DIRS = frozenset({"All Users", "Default", "Default User", "Public"})
_SYSTEM_USER_DIRS_FOLDED = frozenset(name.casefold() for name in _SYSTEM_USER_DIRS)


def discover_user_dirs() -> set[str]:
    """Return the names of real user profile directories under C:/Users."""
    names: set[str] = set()
    try:
        with os.scandir("C:/Users") as scandir_iter:
            names = {entry.name for entry in scandir_iter if _entry_is_dir(entry)}
    except OSError:
        pass
    try:
        names.add(Path.home().name)
    except Exception:
        pass
    return {name for name in names if name.casefold() not in _SYSTEM_USER_DIRS_FOLDED}


def anonymize_destination_path(
    dst_path: Path, *, replacement: str, user_dirs: set[str]
) -> Path:
    """Replace every real ``C:/Users/<user>`` directory with ``replacement``.

    Only C-drive paths of the form ``.../C/Users/<real-user>/...`` are
    affected; other drives, system directories, and unknown names are left
    untouched. All occurrences are replaced.
    """
    user_dirs_folded = {name.casefold() for name in user_dirs}
    parts = list(dst_path.parts)
    for idx in range(len(parts) - 2):
        if (
            parts[idx].casefold() == "c"
            and parts[idx + 1].casefold() == "users"
            and parts[idx + 2].casefold() in user_dirs_folded
        ):
            parts[idx + 2] = replacement
    return Path(*parts)


def _is_within_destination(path: Path, dest_root: Path | None) -> bool:
    """Return True when path equals or lives inside the backup destination root.

    The destination holds real backup output; a source tree containing it (or
    a source located inside it) is never analysed.
    """
    if dest_root is None:
        return False
    try:
        path = path.resolve()
    except OSError:
        pass
    return path == dest_root or dest_root in path.parents


def _validate_parent_src_paths(obj: "FileCategory", val: Any) -> Any:
    def skip(val_parent_src_paths: Any) -> Any:
        obj.output.report(
            f"[gray]Skipped unfound parent source paths for {val_parent_src_paths} for category {obj.category_name} under profile {obj.profile_name}.[/gray]",
            filter_noise=False,
        )
        obj.enabled = False
        return _SKIP

    def check_dir_path(paths: list[Path]) -> bool:
        for path in paths:
            if path.is_dir():
                return True
        return False

    if isinstance(val, GeneratorType) or isinstance(val, map):
        paths = list(val)
        if not check_dir_path(paths):
            # Original setter stored the resolved list before disabling the category.
            obj._parent_src_paths = paths
            return skip(paths)
        return paths
    if isinstance(val, Path):
        src_path = val
        if not src_path.exists():
            return skip(src_path)
        if src_path.is_file():
            return skip(src_path)
        return [val]
    if isinstance(val, str):
        if "*" in val:
            # Ensure a trailing '*' resolves to a directory path.
            if val[-1:] == "*":
                val = val + "/"
            if val[1:2] == ":":
                root_path = Path(val[0:3])
                if root_path.exists():
                    paths = list(root_path.glob(val[3:]))
                    if not check_dir_path(paths):
                        # Original setter stored the resolved list before disabling.
                        obj._parent_src_paths = paths
                        return skip(paths)
                    return paths
                return skip(val)
            return skip(val)
        src_path = Path(val)
        if not src_path.exists():
            return skip(src_path)
        if src_path.is_file():
            return skip(src_path)
        return [src_path]
    raise ValueError(
        f"Path object, Path glob generator or string is expected from the parentSrcPath parameter for category {obj.category_name} under profile {obj.profile_name}."
    )


def _validate_filter_pattern(obj: "FileCategory", val: Any) -> Any:
    if not isinstance(val, list) and not isinstance(val, Callable):
        raise ValueError(
            f"list or function is expected as the filterPattern parameter for category {obj.category_name} under profile {obj.profile_name}."
        )
    if isinstance(val, list):
        for item in val:
            if not isinstance(item, str):
                raise ValueError(
                    f"a filterPattern list must only contain string as the parameter for category {obj.category_name} under profile {obj.profile_name}."
                )
    return val


class FileCategory(Category):
    """Backup category mirroring files from source paths into a destination tree."""

    parent_src_paths = Validated(_validate_parent_src_paths)
    filter_pattern = Validated(_validate_filter_pattern)

    def __init__(
        self,
        profileName: str,
        categoryName: str,
        enabled: bool,
        recursiveCopy: bool,
        silentReport: bool,
        parentSrcPaths: str | Path | list[Path] | Iterator[Path] | map,
        filterType: str,
        filterPattern: list[str] | Callable,
        *,
        output: Output | None = None,
    ) -> None:
        self._relative_paths: set[str] = set()
        self._relative_paths_order: list[str] = []
        super().__init__(
            profileName,
            categoryName,
            enabled,
            output=output,
            recursive_copy=recursiveCopy,
            silent_report=silentReport,
            parent_src_paths=parentSrcPaths,
            filter_type=filterType,
            filter_pattern=filterPattern,
        )

    def copy_file(
        self,
        session: BackupSession,
        src_path: Path,
        parent_src_path: Path,
        parent_dst_path: Path,
        buffer: list[str],
        *,
        created_dirs: set[Path],
        rel_path: Path | None = None,
    ) -> tuple[int, int]:
        """Copy or dry-run one file and return (count, size) for the file."""
        rel_path_top_parent_src = (
            rel_path if rel_path is not None else src_path.relative_to(parent_src_path)
        )
        rel_path_top_parent_src_str = str(rel_path_top_parent_src)
        self._relative_paths.add(rel_path_top_parent_src_str)
        self._relative_paths_order.append(rel_path_top_parent_src_str)

        dst_path = Path(parent_dst_path, rel_path_top_parent_src)
        src_stat = src_path.stat()
        found_message = session.found_message

        count = 0
        size = 0
        if dst_path.exists():
            if session.config.copy_overwrite or src_stat.st_mtime != dst_path.stat().st_mtime:
                if not session.config.dry_run:
                    try:
                        shutil.copy2(src_path, dst_path)
                        count += 1
                        size += src_stat.st_size
                        buffer.append(
                            f"[white]    {found_message} file: [yellow]{rel_path_top_parent_src_str}[/yellow][/white][blue]({human_readable_size(size)})[/blue]"
                        )
                    except PermissionError:
                        buffer.append(
                            f"[red]    Skip file due to permission error: [yellow]{rel_path_top_parent_src_str}[/yellow][/red]"
                        )
                else:
                    count += 1
                    size += src_stat.st_size
                    buffer.append(
                        f"[white]    {found_message} file: [yellow]{rel_path_top_parent_src_str}[/yellow][/white][blue]({human_readable_size(size)})[/blue]"
                    )
            else:
                buffer.append(
                    f"[gray]    Skip unchanged file: {rel_path_top_parent_src_str}[/gray]"
                )
        else:
            if not session.config.dry_run:
                dst_parent = dst_path.parent
                if dst_parent not in created_dirs:
                    os.makedirs(dst_parent, exist_ok=True)
                    created_dirs.add(dst_parent)
                shutil.copy2(src_path, dst_path)

            buffer.append(
                f"[white]    {found_message} file: [yellow]{rel_path_top_parent_src_str}[/yellow][/white]"
            )
            count += 1
            size += src_stat.st_size

        return count, size

    def iter_copy(
        self,
        session: BackupSession,
        parent_src_path: Path,
        parent_dst_path: Path,
        matched_filter_paths: set[Path],
        buffer: list[str],
        top_parent_src_path: Path | None = None,
        *,
        dest_root: Path | None = None,
    ) -> tuple[int, int, list[str]]:
        """Recursively copy matching files and return (count, size, buffer)."""
        # The backup destination holds real backup output; never analyse it.
        if _is_within_destination(parent_src_path, dest_root):
            return 0, 0, buffer
        if not top_parent_src_path:
            top_parent_src_path = parent_src_path

        filter_pattern = self.filter_pattern
        filter_type = self.filter_type
        recursive_copy = self.recursive_copy
        is_list_filter = isinstance(filter_pattern, list)
        matched_dirs = (
            {path for path in matched_filter_paths if path.is_dir()}
            if is_list_filter
            else set()
        )
        created_dirs: set[Path] = set()

        def walk(current_src_path: Path, rel_prefix: Path) -> tuple[int, int]:
            count_acc = 0
            size_acc = 0
            try:
                with os.scandir(current_src_path) as scandir_iter:
                    entries = list(scandir_iter)
                for entry in entries:
                    src_path = current_src_path / entry.name
                    rel_path = rel_prefix / entry.name
                    if _entry_is_dir(entry):
                        # The backup destination holds real backup output; it is
                        # never analysed or copied as source data.
                        if _is_within_destination(src_path, dest_root):
                            continue
                        if recursive_copy:
                            skip_chk = False
                            if is_list_filter:
                                if filter_type == "exclude":
                                    if src_path in matched_dirs:
                                        skip_chk = True
                                elif filter_type == "include":
                                    if src_path not in matched_dirs:
                                        skip_chk = True
                            else:
                                if filter_type == "exclude" and filter_pattern(src_path):
                                    skip_chk = True
                                    break
                                elif filter_type == "include" and not filter_pattern(src_path):
                                    skip_chk = True
                                    break
                            if skip_chk:
                                continue
                            count, size = walk(src_path, rel_path)
                            count_acc += count
                            size_acc += size
                        else:
                            continue
                    else:
                        if is_list_filter:
                            if filter_type == "exclude" and src_path in matched_filter_paths:
                                continue
                            elif filter_type == "include" and src_path not in matched_filter_paths:
                                continue
                        else:
                            if filter_type == "exclude" and filter_pattern(src_path):
                                continue
                            elif filter_type == "include" and not filter_pattern(src_path):
                                continue
                        count, size = self.copy_file(
                            session,
                            src_path,
                            top_parent_src_path,
                            parent_dst_path,
                            buffer,
                            created_dirs=created_dirs,
                            rel_path=rel_path,
                        )
                        count_acc += count
                        size_acc += size
            except PermissionError:
                session.output.report(
                    f"[red]    Skip directory due to permission error: [yellow]{current_src_path}[/yellow][/red]"
                )
            return count_acc, size_acc

        top_rel_prefix = (
            Path()
            if top_parent_src_path == parent_src_path
            else parent_src_path.relative_to(top_parent_src_path)
        )
        total_count, total_size = walk(parent_src_path, top_rel_prefix)
        return total_count, total_size, buffer

    def iter_sync(
        self,
        relative_paths: set[str],
        parent_dst_path: Path,
        top_parent_dst_path: Path | None = None,
    ) -> list[Path]:
        """Return stale files and empty directories in destination traversal order."""
        if not parent_dst_path.exists():
            return []
        if not top_parent_dst_path:
            top_parent_dst_path = parent_dst_path

        def scan(directory: Path) -> list[os.DirEntry]:
            with os.scandir(directory) as scandir_iter:
                return list(scandir_iter)

        def walk(current_dst_path: Path, entries: list[os.DirEntry]) -> list[Path]:
            stale: list[Path] = []
            for entry in entries:
                dst_path = current_dst_path / entry.name
                if _entry_is_dir(entry):
                    child_entries = scan(dst_path)
                    if not child_entries:
                        stale.append(dst_path)
                    else:
                        stale.extend(walk(dst_path, child_entries))
                else:
                    rel_path_top_parent_dst = str(dst_path.relative_to(top_parent_dst_path))
                    if rel_path_top_parent_dst not in relative_paths:
                        stale.append(dst_path)
            return stale

        return walk(parent_dst_path, scan(parent_dst_path))

    def backup(self, session: BackupSession, buffer: list[str]) -> list[str]:
        """Back up every parent source path, reporting into buffer and returning it."""
        self.output.silent = self.silent_report
        self.backup_count = 0
        self.backup_size = 0

        buffer.append(
            f"  {session.output.timestamp()}[white]Checking up [green bold]{self.profile_name} {self.category_name}[/green bold][/white]..."
        )

        dest_root = session.config.dest_path
        dest_root_resolved = dest_root.resolve() if dest_root is not None else None
        replacement = session.config.anonymize_username
        user_dirs = discover_user_dirs() if replacement is not None else set()
        analyzed_any = False
        seen_dest_paths: set[Path] = set()

        for parent_src_path in self.parent_src_paths:
            # A source inside the backup destination holds real backup output;
            # it is never analysed (nor synced, so its destination can never be
            # flagged as stale).
            if _is_within_destination(parent_src_path, dest_root_resolved):
                buffer.append(
                    f"    {session.output.timestamp()}[gray]Excluded backup destination directory from analysis: [yellow]{parent_src_path}[/yellow][/gray]"
                )
                continue

            # Compose the destination from the source-derived tail only, so a
            # destination root that itself lives under C:/Users/<user> is never
            # rewritten.
            source_tail = Path(
                parent_src_path.anchor[:1],
                parent_src_path.relative_to(parent_src_path.anchor),
            )
            if replacement is not None:
                source_tail = anonymize_destination_path(
                    source_tail, replacement=replacement, user_dirs=user_dirs
                )
            parent_dst_path = Path(
                session.config.dest_path,  # type: ignore[arg-type]
                self.profile_name,
                self.category_name,
                *source_tail.parts,
            )

            # Multiple real users anonymize onto the same destination; a
            # collision would overwrite files and flag the first source's
            # unique files as stale, so the later source is excluded.
            if parent_dst_path in seen_dest_paths:
                buffer.append(
                    f"    {session.output.timestamp()}[yellow]Excluded source with duplicate anonymized destination: [purple]{parent_src_path}[/purple][/yellow]"
                )
                continue
            seen_dest_paths.add(parent_dst_path)

            buffer.append(
                f"    {session.output.timestamp()}[white]Checking up files for [green bold]{self.profile_name} {self.category_name}[/green bold] inside folder: [yellow]{parent_src_path}[/yellow][/white]"
            )
            analyzed_any = True

            matched_filter_paths: set[Path] = set()
            if isinstance(self.filter_pattern, list):
                for pattern in self.filter_pattern:
                    filter_paths = list(parent_src_path.glob(pattern))
                    if len(filter_paths) == 0:
                        continue
                    matched_filter_paths.update(
                        path
                        for path in filter_paths
                        if not _is_within_destination(path, dest_root_resolved)
                    )

            self._relative_paths = set()
            self._relative_paths_order = []
            current_parent_src_count, current_parent_src_size, buffer = self.iter_copy(
                session,
                parent_src_path,
                parent_dst_path,
                matched_filter_paths,
                buffer,
                dest_root=dest_root_resolved,
            )
            self.backup_count += current_parent_src_count
            self.backup_size += current_parent_src_size

            if session.config.copy_sync:
                sync_paths = self.iter_sync(self._relative_paths, parent_dst_path)
                session.record_sync_files(self.profile_name, parent_dst_path, sync_paths)

            if current_parent_src_count > 0:
                buffer.append(
                    f"    {session.output.timestamp()}[white]{session.found_message} [purple bold]{current_parent_src_count}[/purple bold] files of [blue bold]{human_readable_size(current_parent_src_size)}[/blue bold] for [green bold]{self.profile_name} {self.category_name}[/green bold] files inside folder: [yellow]{parent_src_path}[/yellow][/white]"
                )
            else:
                buffer.append(
                    f"    {session.output.timestamp()}[white]Skipped [purple bold]{current_parent_src_count}[/purple bold] files of [blue bold]{human_readable_size(current_parent_src_size)}[/blue bold] for [green bold]{self.profile_name} {self.category_name} {parent_src_path}[/green bold] files inside folder: [yellow]{parent_src_path}[/yellow][/white]"
                )
                for line_idx, line in enumerate(buffer[::-1]):
                    if "Checking up" in line:
                        buffer[-1 - line_idx] = line.replace("Checking up", "Skipped")
                        break

        if self.backup_count > 0:
            buffer.append(
                f"  {session.output.timestamp()}[white]{session.found_message} [purple bold]{self.backup_count}[/purple bold] files of [blue bold]{human_readable_size(self.backup_size)}[/blue bold] for [green bold]{self.profile_name} {self.category_name}[/green bold].[/white]"
            )
        else:
            buffer.append(
                f"  {session.output.timestamp()}[white]Skipped [purple bold]{self.backup_count}[/purple bold] files of [blue bold]{human_readable_size(self.backup_size)}[/blue bold] for [green bold]{self.profile_name} {self.category_name}[/green bold].[/white]"
            )
            # Keep the category header as-is when every source was excluded
            # (no analysis happened at all).
            if analyzed_any:
                for line_idx, line in enumerate(buffer[::-1]):
                    if "Checking up" in line:
                        buffer[-1 - line_idx] = line.replace("Checking up", "Skipped")
                        break

        session.total_backup_count += self.backup_count
        session.total_file_backup_size += self.backup_size

        return buffer


__all__ = ["FileCategory"]
