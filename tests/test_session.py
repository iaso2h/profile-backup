"""Tests for BackupConfig, BackupSession, and log-path resolution."""

from __future__ import annotations

import dataclasses
from pathlib import Path

from profileBackup.config import BackupConfig
from profileBackup.output import Output
from profileBackup.session import BackupSession, _resolve_log_path, resolve_log_path


def test_backup_config_dataclass_fields_and_defaults(monkeypatch, tmp_path):
    monkeypatch.chdir(tmp_path)
    config = BackupConfig()
    field_names = [field.name for field in dataclasses.fields(BackupConfig)]
    assert field_names == [
        "cwd",
        "log_path",
        "dest_path",
        "dry_run",
        "copy_overwrite",
        "copy_sync",
        "remove_empty_header",
        "anonymize_username",
    ]
    assert config.cwd == tmp_path
    assert config.log_path is None
    assert config.dest_path is None
    assert config.dry_run is True
    assert config.copy_overwrite is False
    assert config.copy_sync is True
    assert config.remove_empty_header is False
    assert config.anonymize_username == "Admin"  # real C:/Users dirs -> "Admin"


def test_backup_config_explicit_values(tmp_path):
    log_path = tmp_path / "custom.log"
    dest_path = tmp_path / "backup"
    config = BackupConfig(
        cwd=tmp_path,
        log_path=log_path,
        dest_path=dest_path,
        dry_run=False,
        copy_overwrite=True,
        copy_sync=False,
        remove_empty_header=True,
    )
    assert config.cwd == tmp_path
    assert config.log_path == log_path
    assert config.dest_path == dest_path
    assert config.dry_run is False
    assert config.copy_overwrite is True
    assert config.copy_sync is False
    assert config.remove_empty_header is True


def test_backup_session_defaults_are_independent():
    first = BackupSession()
    second = BackupSession()
    assert isinstance(first.config, BackupConfig)
    assert isinstance(first.output, Output)
    assert first.total_backup_count == 0
    assert first.total_file_backup_size == 0
    assert first.sync_files_to_delete == {}
    assert first.config is not second.config
    assert first.output is not second.output
    assert first.sync_files_to_delete is not second.sync_files_to_delete


def test_found_message_tracks_dry_run():
    config = BackupConfig(dry_run=True)
    session = BackupSession(config=config)
    assert session.found_message == "Found"
    config.dry_run = False
    assert session.found_message == "Backing up"
    config.dry_run = True
    assert session.found_message == "Found"


def test_reset_results_zeros_totals_and_clears_sync_dict_in_place():
    session = BackupSession()
    session.total_backup_count = 7
    session.total_file_backup_size = 4096
    recorded = {Path("C:/dst"): [Path("C:/dst/old.txt")]}
    session.sync_files_to_delete["Prof"] = recorded
    original_dict = session.sync_files_to_delete

    session.reset_results()

    assert session.total_backup_count == 0
    assert session.total_file_backup_size == 0
    assert session.sync_files_to_delete == {}
    assert session.sync_files_to_delete is original_dict


def test_record_sync_files_keeps_list_identity_order_and_empty_keys(tmp_path):
    session = BackupSession()
    first_list: list[Path] = []
    second_list = [tmp_path / "stale.txt"]
    third_list: list[Path] = []

    session.record_sync_files("P1", tmp_path / "parent1", first_list)
    session.record_sync_files("P1", tmp_path / "parent2", second_list)
    session.record_sync_files("P2", tmp_path / "parent3", third_list)

    # Stored object is the same list, so pre-registration + append works.
    first_list.append(tmp_path / "later.txt")
    assert session.sync_files_to_delete["P1"][tmp_path / "parent1"] is first_list
    assert session.sync_files_to_delete["P1"][tmp_path / "parent1"] == [
        tmp_path / "later.txt"
    ]
    assert session.sync_files_to_delete["P1"][tmp_path / "parent2"] is second_list
    assert session.sync_files_to_delete["P2"][tmp_path / "parent3"] is third_list
    assert list(session.sync_files_to_delete) == ["P1", "P2"]
    assert list(session.sync_files_to_delete["P1"]) == [
        tmp_path / "parent1",
        tmp_path / "parent2",
    ]


def test_resolve_log_path_session_and_module_helper(tmp_path, monkeypatch):
    explicit = tmp_path / "explicit.yaml"
    configured = BackupConfig(cwd=tmp_path, log_path=explicit)
    session = BackupSession(config=configured)
    assert session.resolve_log_path() == explicit
    assert resolve_log_path(configured) == explicit
    assert _resolve_log_path(configured) == explicit

    fallback = BackupConfig(cwd=tmp_path, log_path=None)
    session.config = fallback
    assert session.resolve_log_path() == tmp_path / "log.yaml"
    assert resolve_log_path(fallback) == tmp_path / "log.yaml"
    assert _resolve_log_path(fallback) == tmp_path / "log.yaml"

    monkeypatch.chdir(tmp_path)
    assert resolve_log_path() == tmp_path / "log.yaml"
    assert resolve_log_path(None) == tmp_path / "log.yaml"
