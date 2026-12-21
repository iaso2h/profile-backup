from dataclasses import dataclass, field
from pathlib import Path

from .config import BackupConfig
from .output import Output


def _resolve_log_path(config: BackupConfig) -> Path:
    return config.log_path if config.log_path is not None else config.cwd / "log.yaml"


def resolve_log_path(config: BackupConfig | None = None) -> Path:
    """Return config.log_path, falling back to <config.cwd>/log.yaml."""
    return _resolve_log_path(BackupConfig() if config is None else config)


@dataclass
class BackupSession:
    """State shared across a backup run."""

    config: BackupConfig = field(default_factory=BackupConfig)
    output: Output = field(default_factory=Output)
    total_backup_count: int = 0
    total_file_backup_size: int = 0
    sync_files_to_delete: dict[str, dict[Path, list[Path]]] = field(default_factory=dict)

    def __post_init__(self) -> None:
        # Categories constructed while this session's output is in use snapshot
        # the run config from here (e.g. remove_empty_header for .reg write
        # flags, matching the original construction-time behavior).
        if self.output is not None:
            try:
                self.output._backup_config = self.config  # type: ignore[attr-defined]
            except (AttributeError, TypeError):
                pass

    @property
    def found_message(self) -> str:
        """Return 'Found' in dry-run mode, otherwise 'Backing up'."""
        return "Found" if self.config.dry_run else "Backing up"

    def reset_results(self) -> None:
        """Zero both backup totals and clear recorded sync deletions."""
        self.total_backup_count = 0
        self.total_file_backup_size = 0
        self.sync_files_to_delete.clear()

    def record_sync_files(self, profile_name: str, parent_dst_path: Path, paths: list[Path]) -> None:
        """Store sync deletion paths for a profile/destination, including empty lists."""
        profile_sync = self.sync_files_to_delete.setdefault(profile_name, {})
        profile_sync[parent_dst_path] = paths

    def resolve_log_path(self) -> Path:
        """Return config.log_path, falling back to <config.cwd>/log.yaml."""
        return _resolve_log_path(self.config)
