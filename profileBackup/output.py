import ctypes
import ctypes.wintypes
import datetime
import logging
import re
from logging.handlers import RotatingFileHandler
from pathlib import Path
from typing import Any, Callable

from rich.console import Console

_RICH_TAG_RE = re.compile(r"\[/?[a-zA-Z ]+]")
_LOG_MAX_BYTES = 5 * 1024 * 1024
_LOG_BACKUP_COUNT = 3


def _new_log_handler(log_path: Path) -> RotatingFileHandler:
    handler = RotatingFileHandler(
        log_path,
        maxBytes=_LOG_MAX_BYTES,
        backupCount=_LOG_BACKUP_COUNT,
        encoding="utf-8",
    )
    handler.setFormatter(logging.Formatter("%(message)s"))
    return handler


class CONSOLE_SCREEN_BUFFER_INFO(ctypes.Structure):
    """Windows console screen buffer information structure."""

    _fields_ = [
        ("dwSize", ctypes.wintypes._COORD),
        ("dwCursorPosition", ctypes.wintypes._COORD),
        ("wAttributes", ctypes.wintypes.WORD),
        ("srWindow", ctypes.wintypes.SMALL_RECT),
        ("dwMaximumWindowSize", ctypes.wintypes._COORD),
    ]


class Output:
    """Console and log sink replacing the legacy util.print helpers."""

    def __init__(
        self,
        *,
        console: Console | None = None,
        clock: Callable[[], datetime.datetime] | None = None,
        silent: bool = False,
        export_log: bool = False,
        log_path: Path | str | None = None,
    ) -> None:
        """Create an output sink; no log file exists until the first logged message."""
        self.console = console if console is not None else Console()
        self.clock = clock if clock is not None else datetime.datetime.now
        self.silent = silent
        self.export_log = export_log
        self.log_path = log_path
        self.logger = logging.getLogger("profileBackup")
        self.logger.setLevel(logging.INFO)
        self._handler: RotatingFileHandler | None = None
        self._handler_path: Path | None = None

    def report(self, *parts: Any, filter_noise: bool = True, **rich_kwargs: Any) -> None:
        """Print rich parts to the console and, when enabled, append tag-stripped text to the log.

        Single-string messages containing 'skip' (when filter_noise is set) or 'permission error'
        are dropped before printing and logging while not silent.
        """
        if not self.silent:
            if len(parts) == 1 and isinstance(parts[0], str):
                if (filter_noise and "skip" in parts[0].lower()) or "permission error" in parts[0]:
                    return
            self.console.print(*parts, **rich_kwargs)
        if self.export_log:
            converted_parts: list[str] = []
            for part in parts:
                if isinstance(part, str):
                    converted_parts.append(_RICH_TAG_RE.sub("", part))
                else:
                    converted_parts.append(str(part))
            self._ensure_log_handler()
            self.logger.info("\n".join(converted_parts))

    def timestamp(self) -> str:
        """Return the current time as '[M/DD HH:MM:SS]' from the configured clock."""
        now = self.clock()
        return "[{}]".format(str(now.strftime(f"{now.month}/%d %H:%M:%S")))

    def close(self) -> None:
        """Detach and close the log handler created by this output sink."""
        if self._handler is None:
            return
        self.logger.removeHandler(self._handler)
        self._handler.close()
        self._handler = None
        self._handler_path = None

    def _ensure_log_handler(self) -> None:
        """Attach the rotating file handler on first use; replace it when the path changes."""
        if self.log_path is None:
            self.close()
            return
        log_path = Path(self.log_path)
        if self._handler is not None and self._handler_path == log_path:
            return
        self.close()
        handler = _new_log_handler(log_path)
        self.logger.addHandler(handler)
        self._handler = handler
        self._handler_path = log_path


def human_readable_size(size_bytes: int) -> str:
    """Convert bytes to a human-readable string (e.g. '3.14 MB'); zero is '0 B'."""
    if size_bytes == 0:
        return "0 B"

    units = ["B", "KB", "MB", "GB", "TB", "PB", "EB", "ZB", "YB"]
    unit_idx = 0
    size = float(size_bytes)

    while size >= 1024 and unit_idx < len(units) - 1:
        size /= 1024
        unit_idx += 1

    return f"{size:.2f} {units[unit_idx]}"


def console_line_count() -> int:
    """Return console height minus 5 lines, falling back to 40 and flooring at 5."""
    h_console = ctypes.windll.kernel32.GetStdHandle(-11)
    csbi = CONSOLE_SCREEN_BUFFER_INFO()

    if ctypes.windll.kernel32.GetConsoleScreenBufferInfo(h_console, ctypes.byref(csbi)):
        lines_cnt = csbi.srWindow.Bottom - csbi.srWindow.Top + 1
        lines_cnt = lines_cnt - 5
    else:
        lines_cnt = 40

    if lines_cnt <= 0:
        lines_cnt = 5
    return lines_cnt
