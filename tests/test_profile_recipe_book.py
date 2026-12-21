"""Tests for Profile, RecipeBook, collecting, and the backup facade."""

from __future__ import annotations

from types import SimpleNamespace

import pytest

from profileBackup import backup as backup_facade
from profileBackup import category, file_category, profile as profile_module, reg_category, winreg_utils
from profileBackup.category import Category
from profileBackup.file_category import FileCategory
from profileBackup.output import Output
from profileBackup.profile import Profile, RecipeBook, collecting
from profileBackup.reg_category import RegCategory, RegistryCategory


def _make_profile(name: str, enabled: bool = True, *, output=None, categories=None):
    kwargs = {"profileName": name, "categories": [] if categories is None else categories, "enabled": enabled}
    if output is not None:
        kwargs["output"] = output
    return Profile(**kwargs)


def test_backup_facade_exports_exact_names():
    assert backup_facade.__all__ == [
        "Category",
        "FileCategory",
        "Profile",
        "RecipeBook",
        "RegCategory",
        "RegistryCategory",
        "collecting",
        "reg_query_data",
        "regQueryData",
    ]
    assert backup_facade.Profile is profile_module.Profile
    assert backup_facade.RecipeBook is profile_module.RecipeBook
    assert backup_facade.collecting is profile_module.collecting
    assert backup_facade.Category is category.Category
    assert backup_facade.FileCategory is file_category.FileCategory
    assert backup_facade.RegistryCategory is reg_category.RegistryCategory
    assert backup_facade.RegCategory is reg_category.RegCategory
    assert backup_facade.reg_query_data is winreg_utils.query_registry_value
    assert backup_facade.regQueryData is winreg_utils.regQueryData
    assert backup_facade.reg_query_data is backup_facade.regQueryData
    assert issubclass(FileCategory, Category)
    assert issubclass(RegistryCategory, Category)
    assert not issubclass(RegistryCategory, FileCategory)
    assert not issubclass(FileCategory, Profile)


def test_recipe_book_registration_first_wins_order_and_mapping_api():
    book = RecipeBook()
    first = _make_profile("Alpha")
    second = _make_profile("Beta", enabled=False)
    duplicate = _make_profile("Alpha")

    book.register(first)
    book.register(second)
    book.register(duplicate)

    assert len(book) == 2
    assert book.profiles == [first, second]
    assert book["Alpha"] is first
    assert book["Beta"] is second
    assert "Alpha" in book and "Beta" in book and "Gamma" not in book
    with pytest.raises(KeyError):
        _ = book["Gamma"]

    returned = book.profiles
    returned.clear()
    assert book.profiles == [first, second]
    assert book.profiles is not book.profiles


def test_recipe_book_enabled_names_tracks_current_enabled_state():
    book = RecipeBook()
    enabled_first = _make_profile("First", enabled=True)
    disabled = _make_profile("Disabled", enabled=False)
    enabled_second = _make_profile("Second", enabled=True)
    for profile in (enabled_first, disabled, enabled_second):
        book.register(profile)

    assert book.enabled_names() == ["First", "Second"]
    disabled.enabled = True
    assert book.enabled_names() == ["First", "Disabled", "Second"]
    enabled_first.enabled = False
    assert book.enabled_names() == ["Disabled", "Second"]


def test_collecting_registers_enabled_profiles_and_shares_output(capturing_output):
    book = RecipeBook()
    with collecting(book, capturing_output) as yielded:
        assert yielded is book
        inside = _make_profile("Inside", enabled=True)
        disabled_inside = _make_profile("DisabledInside", enabled=False)
        explicit_output = Output()
        explicit = _make_profile("Explicit", enabled=True, output=explicit_output)

    assert book.profiles == [inside, explicit]
    assert inside.output is capturing_output
    assert explicit.output is explicit_output
    assert disabled_inside not in book.profiles
    assert "DisabledInside" not in book

    outside = _make_profile("Outside", enabled=True)
    assert outside not in book.profiles
    assert "Outside" not in book
    assert isinstance(outside.output, Output)


def test_collecting_nested_contexts_restore_outer_book(capturing_output):
    outer = RecipeBook()
    inner = RecipeBook()
    with collecting(outer, capturing_output):
        before = _make_profile("Before", enabled=True)
        with collecting(inner, capturing_output):
            inside_inner = _make_profile("Inner", enabled=True)
        after = _make_profile("After", enabled=True)
    outside = _make_profile("Outside", enabled=True)

    assert outer.profiles == [before, after]
    assert inner.profiles == [inside_inner]
    assert outside not in outer.profiles
    assert outside not in inner.profiles


def test_profile_attributes_str_repr_and_categories_output(capturing_output, tmp_path):
    category_dict = {
        "type": "file",
        "categoryName": "Files",
        "enabled": True,
        "recursiveCopy": True,
        "silentReport": False,
        "parentSrcPaths": tmp_path,
        "filterType": "include",
        "filterPattern": [],
    }
    profile = Profile("MyProfile", [category_dict], True, output=capturing_output)
    assert profile.profile_name == "MyProfile"
    assert profile.enabled is True
    assert profile.backup_count == 0
    assert profile.backup_size == 0
    assert profile.output is capturing_output
    assert len(profile.categories) == 1
    assert profile.categories[0].output is capturing_output
    assert str(profile) == "MyProfile"
    assert repr(profile) == "Profile(profileName=MyProfile)"


class _StubCategory:
    def __init__(self, name, enabled=True, count=0, size=0, return_new_buffer=False):
        self.category_name = name
        self.enabled = enabled
        self.backup_count = count
        self.backup_size = size
        self.return_new_buffer = return_new_buffer
        self.seen_buffer = None
        self.calls = 0

    def backup(self, session, buffer):
        self.calls += 1
        self.seen_buffer = buffer
        if self.return_new_buffer:
            return list(buffer) + [f"new-{self.category_name}"]
        return buffer


def test_profile_backup_runs_enabled_categories_and_accumulates():
    profile = _make_profile("Prof")
    profile._categories = [
        _StubCategory("One", enabled=True, count=2, size=100),
        _StubCategory("Off", enabled=False, count=99, size=999),
        _StubCategory("Two", enabled=True, count=3, size=50, return_new_buffer=True),
    ]
    session = SimpleNamespace()
    buffer = ["start"]
    result = profile.backup(session, buffer)

    assert result == ["start", "new-Two"]
    assert result is not buffer
    assert profile.backup_count == 5
    assert profile.backup_size == 150
    assert profile._categories[0].calls == 1
    assert profile._categories[1].calls == 0
    assert profile._categories[2].calls == 1
    assert profile._categories[0].seen_buffer is buffer
    assert profile._categories[2].seen_buffer is buffer


def test_profile_disabled_still_has_zero_counts_and_no_registration(capturing_output):
    book = RecipeBook()
    with collecting(book, capturing_output):
        profile = _make_profile("Disabled", enabled=False)
    assert profile.enabled is False
    assert profile.backup_count == 0
    assert profile.backup_size == 0
    assert book.profiles == []


def test_direct_category_backup_updates_session_totals(capturing_output, tmp_path):
    from profileBackup.config import BackupConfig
    from profileBackup.session import BackupSession

    source = tmp_path / "legacy_src"
    source.mkdir()
    (source / "a.txt").write_bytes(b"12345")
    original = {
        "type": "file",
        "categoryName": "LegacyCat",
        "enabled": True,
        "recursiveCopy": True,
        "silentReport": False,
        "parentSrcPaths": source,
        "filterType": "include",
        "filterPattern": ["a.txt"],
    }
    profile = Profile("LegacyProfile", [original], True, output=capturing_output)
    assert profile.profile_name == "LegacyProfile"
    assert profile.backup_count == 0 and profile.backup_size == 0

    category = profile.categories[0]
    assert category.profile_name == "LegacyProfile"
    assert category.category_name == "LegacyCat"
    assert category.recursive_copy is True
    assert category.parent_src_paths == [source]
    assert category.filter_type == "include"

    session = BackupSession(
        config=BackupConfig(
            cwd=tmp_path,
            dest_path=tmp_path / "Profiles",
            dry_run=True,
            anonymize_username=None,
        ),
        output=capturing_output,
    )
    buffer: list[str] = []
    category.backup(session, buffer)

    assert category.backup_count == 1
    assert category.backup_size == 5
    assert session.total_backup_count == 1
    assert session.total_file_backup_size == 5
    # Profile-level counts are accumulated by Profile.backup / the CLI, not by
    # a direct category backup.
    assert profile.backup_count == 0
    assert profile.backup_size == 0
    assert "LegacyProfile" in session.sync_files_to_delete
