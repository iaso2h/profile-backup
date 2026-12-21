from dataclasses import dataclass, field
from pathlib import Path


@dataclass
class BackupConfig:
    """Configuration for a backup run."""

    cwd: Path = field(default_factory=Path.cwd)
    log_path: Path | None = None
    dest_path: Path | None = None
    dry_run: bool = True
    copy_overwrite: bool = False
    copy_sync: bool = True
    remove_empty_header: bool = False
    # Real user directories under C:/Users in destination paths are replaced
    # with this name (e.g. "Admin"); None disables the replacement.
    anonymize_username: str | None = "Admin"
