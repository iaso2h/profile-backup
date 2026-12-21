"""Tests for profileBackup.output.Output and pure helper functions."""

from __future__ import annotations

import ctypes
import datetime
import logging
from types import SimpleNamespace

import pytest

from profileBackup import output as output_module
from profileBackup.output import (
    CONSOLE_SCREEN_BUFFER_INFO,
    Output,
    _RICH_TAG_RE,
    console_line_count,
    human_readable_size,
)


def _console_text(output: Output) -> str:
    return output.console.file.getvalue()


def _log_text(path) -> str:
    return path.read_text(encoding="utf-8")


def test_output_public_attributes_and_logger(make_output, fixed_clock, tmp_path):
    out = make_output(export_log=True, log_path=tmp_path / "log.yaml")
    assert out.silent is False
    assert out.export_log is True
    assert out.log_path == tmp_path / "log.yaml"
    assert out.clock is fixed_clock
    assert out.console is not None
    assert out.logger is logging.getLogger("profileBackup")
    assert out.logger.level == logging.INFO
    assert _RICH_TAG_RE.pattern == r"\[/?[a-zA-Z ]+]"
    assert issubclass(CONSOLE_SCREEN_BUFFER_INFO, ctypes.Structure)


def test_report_single_string_skip_returns_before_console_and_log(make_output, tmp_path):
    log_path = tmp_path / "log.yaml"
    out = make_output(export_log=True, log_path=log_path)

    out.report("[red]Skipped file[/red]")  # contains 'skip' case-insensitively

    assert _console_text(out) == ""
    assert not log_path.exists()
    assert out._handler is None


def test_report_single_string_permission_error_returns_before_console_and_log(
    make_output, tmp_path
):
    log_path = tmp_path / "log.yaml"
    out = make_output(export_log=True, log_path=log_path)

    out.report("permission error while reading")

    assert _console_text(out) == ""
    assert not log_path.exists()
    assert out._handler is None


def test_report_permission_error_filter_is_case_sensitive_quirk(make_output, tmp_path):
    log_path = tmp_path / "log.yaml"
    out = make_output(export_log=True, log_path=log_path)

    out.report("Permission error is visible")

    assert "Permission error is visible" in _console_text(out)
    assert log_path.exists()
    assert _log_text(log_path) == "Permission error is visible\n"


def test_report_skip_filter_can_be_disabled(make_output, tmp_path):
    log_path = tmp_path / "log.yaml"
    out = make_output(export_log=True, log_path=log_path)

    out.report("[gray]Skipped explicitly[/gray]", filter_noise=False)

    assert "Skipped explicitly" in _console_text(out)
    assert _log_text(log_path) == "Skipped explicitly\n"


def test_report_permission_error_still_filtered_when_filter_noise_false(
    make_output, tmp_path
):
    log_path = tmp_path / "log.yaml"
    out = make_output(export_log=True, log_path=log_path)

    out.report("permission error with filter off", filter_noise=False)

    assert _console_text(out) == ""
    assert not log_path.exists()
    assert out._handler is None


def test_report_multi_arg_bypasses_single_string_noise_filter(make_output, tmp_path):
    log_path = tmp_path / "log.yaml"
    out = make_output(export_log=True, log_path=log_path)

    out.report("skip", "multi-arg")
    out.report("permission error", 42)

    console_text = _console_text(out)
    assert "skip multi-arg" in console_text
    assert "permission error 42" in console_text
    assert _log_text(log_path) == "skip\nmulti-arg\npermission error\n42\n"


def test_report_silent_bypasses_noise_filter_and_still_logs(make_output, tmp_path):
    log_path = tmp_path / "log.yaml"
    out = make_output(silent=True, export_log=True, log_path=log_path)

    out.report("[gray]Skipped quietly[/gray]")
    out.report("permission error quietly")

    assert _console_text(out) == ""
    assert _log_text(log_path) == "Skipped quietly\npermission error quietly\n"


def test_report_silent_without_export_log_produces_nothing(make_output, tmp_path):
    log_path = tmp_path / "log.yaml"
    out = make_output(silent=True, export_log=False, log_path=log_path)

    out.report("anything")
    out.report("skip too")

    assert _console_text(out) == ""
    assert not log_path.exists()
    assert out._handler is None


def test_report_strips_rich_tags_for_log_and_stringifies_parts(make_output, tmp_path):
    log_path = tmp_path / "log.yaml"
    out = make_output(export_log=True, log_path=log_path)

    out.report("[bold yellow]Hello[/bold yellow]", "[green]World[/green]")
    out.report("count", 3, True)
    out.report("[red]A[/red] [1] [a b] [/]")

    console_text = _console_text(out)
    assert "Hello World" in console_text
    assert "count 3 True" in console_text
    lines = _log_text(log_path).splitlines()
    assert lines[:2] == ["Hello", "World"]
    assert lines[2:5] == ["count", "3", "True"]
    # Only tags made of letters/spaces are stripped; numeric/empty tags remain.
    assert lines[5:] == ["A [1]  [/]"]


def test_handler_and_log_file_are_lazy(make_output, tmp_path):
    log_path = tmp_path / "log.yaml"
    out = make_output(export_log=True, log_path=log_path)
    logger = logging.getLogger("profileBackup")
    handlers_before = list(logger.handlers)

    assert out._handler is None
    assert not log_path.exists()
    assert list(logger.handlers) == handlers_before

    out.report("first logged message")

    assert out._handler is not None
    assert out._handler in logger.handlers
    assert log_path.exists()
    assert _log_text(log_path) == "first logged message\n"
    out.close()
    assert out._handler is None
    assert out._handler not in logger.handlers


def test_no_handler_or_file_without_export_log_or_log_path(make_output, tmp_path):
    logger = logging.getLogger("profileBackup")
    handlers_before = list(logger.handlers)

    disabled = make_output(export_log=False, log_path=tmp_path / "disabled.yaml")
    disabled.report("not logged")
    assert disabled._handler is None
    assert not (tmp_path / "disabled.yaml").exists()
    assert list(logger.handlers) == handlers_before

    no_path = make_output(export_log=True, log_path=None)
    no_path.report("also not logged")
    assert no_path._handler is None
    assert list(logger.handlers) == handlers_before
    assert list(tmp_path.glob("*.yaml")) == []


def test_changing_log_path_replaces_handler_and_close_removes_it(make_output, tmp_path):
    logger = logging.getLogger("profileBackup")
    first_path = tmp_path / "first.yaml"
    second_path = tmp_path / "second.yaml"
    out = make_output(export_log=True, log_path=first_path)

    out.report("one")
    first_handler = out._handler
    assert first_handler is not None
    assert first_handler in logger.handlers
    out.report("two")
    assert out._handler is first_handler
    assert logger.handlers.count(first_handler) == 1
    assert _log_text(first_path) == "one\ntwo\n"

    out.log_path = second_path
    out.report("three")
    assert out._handler is not first_handler
    assert first_handler not in logger.handlers
    assert out._handler in logger.handlers
    assert _log_text(first_path) == "one\ntwo\n"
    assert _log_text(second_path) == "three\n"

    second_handler = out._handler
    out.log_path = None
    out.report("four")
    assert out._handler is None
    assert second_handler not in logger.handlers
    assert _log_text(second_path) == "three\n"

    out.log_path = tmp_path / "third.yaml"
    out.report("five")
    third_handler = out._handler
    assert third_handler is not None and third_handler in logger.handlers
    out.close()
    assert out._handler is None
    assert third_handler not in logger.handlers
    out.close()  # idempotent
    assert (tmp_path / "third.yaml").read_text(encoding="utf-8") == "five\n"


def test_log_file_uses_utf8_and_plain_message_format(make_output, tmp_path):
    log_path = tmp_path / "unicode.yaml"
    out = make_output(export_log=True, log_path=log_path)

    out.report("héllo 中文")

    assert _log_text(log_path) == "héllo 中文\n"


def test_timestamp_format(make_output):
    out = make_output(clock=lambda: datetime.datetime(2026, 5, 7, 8, 3, 9))
    assert out.timestamp() == "[5/07 08:03:09]"

    out.clock = lambda: datetime.datetime(2026, 12, 31, 23, 59, 58)
    assert out.timestamp() == "[12/31 23:59:58]"

    out.clock = lambda: datetime.datetime(2026, 1, 5, 0, 0, 1)
    assert out.timestamp() == "[1/05 00:00:01]"


def test_timestamp_calls_clock_each_time(make_output):
    times = iter(
        [
            datetime.datetime(2026, 5, 7, 8, 3, 9),
            datetime.datetime(2026, 5, 7, 8, 3, 10),
        ]
    )
    calls = []

    def clock():
        calls.append(1)
        return next(times)

    out = make_output(clock=clock)
    assert out.timestamp() == "[5/07 08:03:09]"
    assert out.timestamp() == "[5/07 08:03:10]"
    assert len(calls) == 2


@pytest.mark.parametrize(
    ("size_bytes", "expected"),
    [
        (0, "0 B"),
        (1, "1.00 B"),
        (512, "512.00 B"),
        (1023, "1023.00 B"),
        (1024, "1.00 KB"),
        (1280, "1.25 KB"),
        (1025, "1.00 KB"),
        (1024 * 1024 - 1, "1024.00 KB"),
        (1024**2, "1.00 MB"),
        (1024**3, "1.00 GB"),
        (1024**4, "1.00 TB"),
        (1024**5, "1.00 PB"),
        (1024**6, "1.00 EB"),
        (1024**7, "1.00 ZB"),
        (1024**8, "1.00 YB"),
        (1024**9, "1024.00 YB"),  # capped at YB
        (-1, "-1.00 B"),  # negative values are never divided
        (-1024, "-1024.00 B"),
        (-2048, "-2048.00 B"),
    ],
)
def test_human_readable_size(size_bytes, expected):
    assert human_readable_size(size_bytes) == expected


class _FakeKernel32:
    def __init__(self, *, ok: bool, top: int = 0, bottom: int = 0, handle: int = 12345):
        self.ok = ok
        self.top = top
        self.bottom = bottom
        self.handle = handle
        self.std_handle_args = []
        self.info_calls = []

    def GetStdHandle(self, which):
        self.std_handle_args.append(which)
        return self.handle

    def GetConsoleScreenBufferInfo(self, handle, csbi):
        self.info_calls.append(handle)
        csbi.srWindow.Top = self.top
        csbi.srWindow.Bottom = self.bottom
        return 1 if self.ok else 0


@pytest.mark.parametrize(
    ("ok", "top", "bottom", "expected"),
    [
        (True, 0, 29, 25),
        (True, 0, 30, 26),
        (True, 1, 10, 5),
        (True, 1, 5, 5),
        (True, 5, 8, 5),
        (False, 0, 100, 40),
        (False, 0, 1, 40),
    ],
)
def test_console_line_count_arithmetic(monkeypatch, ok, top, bottom, expected):
    kernel32 = _FakeKernel32(ok=ok, top=top, bottom=bottom, handle=987)
    fake_ctypes = SimpleNamespace(
        windll=SimpleNamespace(kernel32=kernel32),
        byref=lambda obj: obj,
    )
    monkeypatch.setattr(output_module, "ctypes", fake_ctypes)

    assert console_line_count() == expected
    assert kernel32.std_handle_args == [-11]
    assert kernel32.info_calls == [987]
