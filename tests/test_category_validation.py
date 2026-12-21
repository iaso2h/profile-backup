"""Validation, descriptor, and Profile.categories parity tests."""

from __future__ import annotations

import re
from pathlib import Path
from types import SimpleNamespace

import pytest

from profileBackup import category as category_module
from profileBackup.category import (
    Category,
    Validated,
    _SKIP,
    bool_validator,
    callable_validator,
    list_validator,
    str_validator,
    validate_categories,
    validate_category_name,
    validate_enabled,
    validate_filter_type,
    validate_profile_name,
    validate_recursive_copy,
    validate_silent_report,
    validate_strip_path_value,
)
from profileBackup.file_category import FileCategory
from profileBackup.profile import Profile
from profileBackup.reg_category import RegCategory, RegistryCategory


def _console_text(output) -> str:
    return output.console.file.getvalue()


def _make_file_category(output, tmp_path, **overrides):
    args = {
        "profileName": "Prof",
        "categoryName": "Cat",
        "enabled": True,
        "recursiveCopy": True,
        "silentReport": False,
        "parentSrcPaths": tmp_path,
        "filterType": "include",
        "filterPattern": [],
        "output": output,
    }
    args.update(overrides)
    return FileCategory(**args)


def _make_reg_category(output, fake_winreg, key_path=r"Software\Alias", **overrides):
    fake_winreg.add_key("HKEY_CURRENT_USER", key_path)
    args = {
        "profileName": "Prof",
        "categoryName": "Reg",
        "enabled": True,
        "recursiveCopy": True,
        "silentReport": False,
        "stripPathValue": True,
        "parentPaths": "HKEY_CURRENT_USER/" + key_path.replace("\\", "/"),
        "filterType": "include",
        "filterPattern": [".*"],
        "output": output,
    }
    args.update(overrides)
    return RegistryCategory(**args)


# ---------------------------------------------------------------------------
# Direct validator messages
# ---------------------------------------------------------------------------
def test_validator_factories_and_message_factories():
    obj = SimpleNamespace(name="Thing")

    assert bool_validator("bad")(obj, True) is True
    with pytest.raises(ValueError, match="^bad$"):
        bool_validator("bad")(obj, 1)

    calls = []

    def message(o, value):
        calls.append((o, value))
        return f"bad {o.name}: {value!r}"

    with pytest.raises(ValueError) as exc_info:
        bool_validator(message)(obj, "yes")
    assert str(exc_info.value) == "bad Thing: 'yes'"
    assert calls == [(obj, "yes")]

    assert str_validator("bad")(obj, "") == ""
    with pytest.raises(ValueError, match="^bad$"):
        str_validator("bad")(obj, 3)

    assert list_validator("bad")(obj, []) == []
    with pytest.raises(ValueError, match="^bad$"):
        list_validator("bad")(obj, (1, 2))

    func = lambda *_: None  # noqa: E731
    assert callable_validator("bad")(obj, func) is func
    with pytest.raises(ValueError, match="^bad$"):
        callable_validator("bad")(obj, 3)


def test_validate_profile_name_and_enabled_and_categories_direct():
    assert validate_profile_name(None, "Name") == "Name"
    with pytest.raises(ValueError) as exc_info:
        validate_profile_name(None, 123)
    assert str(exc_info.value) == "string value is expected for Profile name."

    assert validate_enabled(None, False) is False
    with pytest.raises(ValueError) as exc_info:
        validate_enabled(None, "yes")
    assert str(exc_info.value) == "bool value is expected from the enabled parameter."

    profile_obj = SimpleNamespace(profile_name="Prof")
    assert validate_categories(profile_obj, []) == []
    with pytest.raises(ValueError) as exc_info:
        validate_categories(profile_obj, {})
    assert str(exc_info.value) == "list is expceted for categories under Profile Prof."


def test_validate_category_name_direct():
    obj = SimpleNamespace(profile_name="Prof", category_name="Cat")
    assert validate_category_name(obj, "Cat2") == "Cat2"
    with pytest.raises(ValueError) as exc_info:
        validate_category_name(obj, 123)
    assert (
        str(exc_info.value)
        == "string value is expected from the categoryName parameter for category Cat under profile Prof."
    )


def test_validate_filter_type_direct():
    obj = SimpleNamespace(profile_name="Prof", category_name="Cat")
    assert validate_filter_type(obj, "include") == "include"
    assert validate_filter_type(obj, "exclude") == "exclude"

    with pytest.raises(ValueError) as exc_info:
        validate_filter_type(obj, 3)
    assert (
        str(exc_info.value)
        == "string is expected from the filterType parameter for category Cat under profile Prof."
    )

    for bad in ("Include", "", "both", "EXCLUDE"):
        with pytest.raises(ValueError) as exc_info:
            validate_filter_type(obj, bad)
        assert (
            str(exc_info.value)
            == f"filterType parameter must be either 'include' or 'exclude' for category Cat under profile Prof."
        )


# ---------------------------------------------------------------------------
# Category validator messages through real category objects
# ---------------------------------------------------------------------------
@pytest.mark.parametrize(
    ("attr", "bad_value", "expected_message"),
    [
        (
            "category_name",
            123,
            "string value is expected from the categoryName parameter for category Cat under profile Prof.",
        ),
        (
            "profile_name",
            456,
            "string value is expected for Profile name.",
        ),
        (
            "enabled",
            "yes",
            "bool value is expected from the enabled parameter.",
        ),
        (
            "recursive_copy",
            "yes",
            "bool value is expected from the recursiveCopy parameter for category Cat under configuration Prof.",
        ),
        (
            "silent_report",
            1,
            "bool is expected from the silentReport parameter for category Cat under profile Prof.",
        ),
        (
            "filter_type",
            3,
            "string is expected from the filterType parameter for category Cat under profile Prof.",
        ),
        (
            "filter_type",
            "bad",
            "filterType parameter must be either 'include' or 'exclude' for category Cat under profile Prof.",
        ),
        (
            "filter_pattern",
            "not-a-list",
            "list or function is expected as the filterPattern parameter for category Cat under profile Prof.",
        ),
        (
            "filter_pattern",
            [1],
            "a filterPattern list must only contain string as the parameter for category Cat under profile Prof.",
        ),
        (
            "parent_src_paths",
            123,
            "Path object, Path glob generator or string is expected from the parentSrcPath parameter for category Cat under profile Prof.",
        ),
    ],
)
def test_file_category_setters_messages(
    capturing_output, tmp_path, attr, bad_value, expected_message
):
    cat = _make_file_category(capturing_output, tmp_path)
    with pytest.raises(ValueError) as exc_info:
        setattr(cat, attr, bad_value)
    assert str(exc_info.value) == expected_message


def test_file_category_construction_invalid_category_name_raises_value_error(
    capturing_output, tmp_path
):
    with pytest.raises(ValueError) as exc_info:
        _make_file_category(capturing_output, tmp_path, categoryName=123)
    assert (
        str(exc_info.value)
        == "string value is expected from the categoryName parameter for category 123 under profile Prof."
    )


@pytest.mark.parametrize(
    ("overrides", "expected_message"),
    [
        (
            {"stripPathValue": "x"},
            "bool is expected from the stripePathValue parameter for category Reg under profile Prof.",
        ),
        (
            {"filterPattern": "bad"},
            "list value is expected as the filterPattern parameter for category Reg under profile Prof.",
        ),
        (
            {"filterPattern": [1]},
            "string value is expected in the filterPattern list for category Reg under profile Prof.",
        ),
        (
            {"keyPathNamingConvention": 123},
            "function value is expected as the parentPathsNamingConvention parameter for category Reg under profile Prof.",
        ),
    ],
)
def test_registry_category_validation_messages(
    capturing_output, fake_winreg, overrides, expected_message
):
    with pytest.raises(ValueError) as exc_info:
        _make_reg_category(capturing_output, fake_winreg, **overrides)
    assert str(exc_info.value) == expected_message


def test_validate_strip_path_value_direct():
    obj = SimpleNamespace(profile_name="Prof", category_name="Reg")
    assert validate_strip_path_value(obj, True) is True
    with pytest.raises(ValueError) as exc_info:
        validate_strip_path_value(obj, 1)
    assert (
        str(exc_info.value)
        == "bool is expected from the stripePathValue parameter for category Reg under profile Prof."
    )


# ---------------------------------------------------------------------------
# Validated descriptor and _SKIP semantics
# ---------------------------------------------------------------------------
def test_validated_descriptor_get_set_and_skip():
    seen = []

    def validator(obj, value):
        seen.append((obj, value))
        return _SKIP if value == "skip" else value

    class Holder:
        value = Validated(validator)

    assert isinstance(Holder.value, Validated)
    holder = Holder()
    with pytest.raises(AttributeError):
        _ = holder.value

    holder.value = "first"
    assert holder.value == "first"
    assert holder._value == "first"

    # _SKIP does not store; existing value is preserved.
    holder.value = "skip"
    assert holder.value == "first"
    assert seen == [(holder, "first"), (holder, "skip")]


def test_skip_assignment_leaves_unfound_parent_attribute_unset(capturing_output, tmp_path):
    missing = tmp_path / "does-not-exist"
    cat = FileCategory(
        "Prof",
        "Cat",
        True,
        True,
        False,
        missing,
        "include",
        [],
        output=capturing_output,
    )
    assert cat.enabled is False
    assert not hasattr(cat, "parent_src_paths")
    with pytest.raises(AttributeError):
        _ = cat.parent_src_paths
    assert (
        _console_text(capturing_output).strip()
        == f"Skipped unfound parent source paths for {missing} for category Cat under profile Prof."
    )


@pytest.fixture
def not_a_dir_file(tmp_path):
    path = tmp_path / "a_file.txt"
    path.write_text("data", encoding="utf-8")
    return path


@pytest.mark.parametrize("kind", ["missing_path", "file_path", "missing_str", "file_str"])
def test_unfound_parent_source_path_variants(
    capturing_output, tmp_path, not_a_dir_file, kind
):
    if kind == "missing_path":
        value = tmp_path / "missing"
        rendered = str(value)
    elif kind == "file_path":
        value = not_a_dir_file
        rendered = str(value)
    elif kind == "missing_str":
        value = str(tmp_path / "missing")
        rendered = value
    else:
        value = str(not_a_dir_file)
        rendered = value

    cat = FileCategory(
        "Prof", "Cat", True, True, False, value, "include", [], output=capturing_output
    )
    assert cat.enabled is False
    assert not hasattr(cat, "parent_src_paths")
    assert (
        _console_text(capturing_output).strip()
        == f"Skipped unfound parent source paths for {rendered} for category Cat under profile Prof."
    )


def test_generator_parent_source_paths_skip_message_and_map_support(
    capturing_output, tmp_path
):
    missing_a = tmp_path / "a"
    missing_b = tmp_path / "b"
    cat = FileCategory(
        "Prof",
        "Cat",
        True,
        True,
        False,
        (path for path in (missing_a, missing_b)),
        "include",
        [],
        output=capturing_output,
    )
    assert cat.enabled is False
    assert cat.parent_src_paths == [missing_a, missing_b]
    assert (
        _console_text(capturing_output).strip()
        == f"Skipped unfound parent source paths for {[missing_a, missing_b]} for category Cat under profile Prof."
    )

    found_dir = tmp_path / "found"
    found_dir.mkdir()
    cat2 = FileCategory(
        "Prof",
        "Cat",
        True,
        True,
        False,
        map(Path, [str(missing_a), str(found_dir)]),
        "include",
        [],
        output=capturing_output,
    )
    assert cat2.enabled is True
    assert cat2.parent_src_paths == [missing_a, found_dir]


def test_string_glob_parent_source_path_drive_and_skip(capturing_output, tmp_path):
    root = tmp_path / "glob_root"
    root.mkdir()
    (root / "sub1").mkdir()
    (root / "sub2").mkdir()
    (root / "plain.txt").write_text("x", encoding="utf-8")

    # Trailing '*' gets a '/' appended before globbing; matches directories only.
    pattern = str(root / "*")
    cat = FileCategory(
        "Prof", "Cat", True, True, False, pattern, "include", [], output=capturing_output
    )
    assert cat.enabled is True
    assert set(cat.parent_src_paths) == {root / "sub1", root / "sub2"}

    # Drive-less string glob is rejected with the same skip message (trailing '*' added).
    nodrive = "relative/path/*"
    cat2 = FileCategory(
        "Prof",
        "Cat",
        True,
        True,
        False,
        nodrive,
        "include",
        [],
        output=capturing_output,
    )
    assert cat2.enabled is False
    assert not hasattr(cat2, "parent_src_paths")
    assert (
        f"Skipped unfound parent source paths for {nodrive}/ for category Cat under profile Prof."
        in _console_text(capturing_output)
    )

    # Drive glob with no matching directory also skips.
    empty_pattern = str(root / "nomatch*")
    cat3 = FileCategory(
        "Prof",
        "Cat",
        True,
        True,
        False,
        empty_pattern,
        "include",
        [],
        output=capturing_output,
    )
    assert cat3.enabled is False
    # The drive-root glob branch stored the resolved (empty) list before skip().
    assert cat3.parent_src_paths == []


def test_disabled_category_skips_field_validation(capturing_output, tmp_path):
    cat = FileCategory(
        "Prof",
        "Cat",
        False,
        "not-bool",
        "not-bool",
        tmp_path / "missing",
        "not-a-filter-type",
        "not-a-filter-pattern",
        output=capturing_output,
    )
    assert cat.enabled is False
    assert cat.backup_count == 0
    assert cat.backup_size == 0
    assert cat.output is capturing_output
    assert not hasattr(cat, "recursive_copy")
    assert not hasattr(cat, "parent_src_paths")
    assert not hasattr(cat, "filter_pattern")
    assert _console_text(capturing_output) == ""


def test_disabled_profile_still_validates_categories(capturing_output, tmp_path):
    with pytest.raises(ValueError) as exc_info:
        Profile("P", {}, False, output=capturing_output)
    assert str(exc_info.value) == "list is expceted for categories under Profile P."

    with pytest.raises(ValueError) as exc_info:
        Profile(
            "P",
            [{"type": "bogus", "categoryName": "Cat"}],
            False,
            output=capturing_output,
        )
    assert str(exc_info.value) == "Invalid category type bogus for category Cat under Profile P."


# ---------------------------------------------------------------------------
# RegistryCategory parent-path validation
# ---------------------------------------------------------------------------
def test_registry_parent_paths_valid_and_compiled_filters(capturing_output, fake_winreg):
    fake_winreg.add_key("HKEY_CURRENT_USER", r"Software\Alias")
    original = "HKEY_CURRENT_USER/Software/Alias"
    cat = RegistryCategory(
        "Prof",
        "Reg",
        True,
        True,
        False,
        True,
        original,
        "include",
        ["a.*", "^b$"],
        output=capturing_output,
    )
    assert cat.enabled is True
    assert cat.key_rel_paths == ["Software\\Alias"]
    assert cat.root_key_str == "HKEY_CURRENT_USER"
    assert cat.root_key == fake_winreg.HKEY_CURRENT_USER
    assert cat.parent_paths == original
    assert [pattern.pattern for pattern in cat.filter_pattern] == ["a.*", "^b$"]
    assert all(isinstance(pattern, re.Pattern) for pattern in cat.filter_pattern)
    assert cat.strip_path_value is True
    assert _console_text(capturing_output) == ""


@pytest.mark.parametrize(
    ("parent_path", "root_key_str", "expected_message_part"),
    [
        (
            "HKEY_CURRENT_USER/Software/Missing",
            None,
            "Skipped unfound registry parent path for HKEY_CURRENT_USER/Software/Missing for category Reg under profile Prof.",
        ),
        (
            "HKEY_CURRENT_USER/Software/Missing.*",
            "HKEY_CURRENT_USER",
            "Skipped unfound registry parent path for HKEY_CURRENT_USER/Software/Missing.* for category Reg under profile Prof.",
        ),
    ],
)
def test_registry_unfound_parent_paths_leave_attribute_unset(
    capturing_output, fake_winreg, parent_path, root_key_str, expected_message_part
):
    fake_winreg.add_key("HKEY_CURRENT_USER", r"Software\Present")
    cat = RegistryCategory(
        "Prof",
        "Reg",
        True,
        True,
        False,
        True,
        parent_path,
        "include",
        [".*"],
        output=capturing_output,
    )
    assert cat.enabled is False
    assert cat.key_rel_paths == []
    assert cat.root_key_str == root_key_str
    assert cat.root_key is None
    assert not hasattr(cat, "parent_paths")
    with pytest.raises(AttributeError):
        _ = cat.parent_paths
    assert _console_text(capturing_output).strip() == expected_message_part


def test_registry_constructor_unfound_path_keeps_attributes_unset(
    capturing_output, fake_winreg
):
    # Disabled registry categories never validate parentPaths at all.
    cat = RegistryCategory(
        "Prof",
        "Reg",
        False,
        True,
        False,
        True,
        "INVALID/anything",
        "include",
        ["bad-regex["],
        output=capturing_output,
    )
    assert cat.enabled is False
    assert cat.root_key is None
    assert cat.root_key_str is None
    assert cat.key_rel_paths == []
    assert not hasattr(cat, "parent_paths")
    assert not hasattr(cat, "filter_pattern")


@pytest.mark.parametrize(
    ("parent_path", "exc_type", "expected_message"),
    [
        (
            123,
            ValueError,
            "errors occured when parsing recipe for category Reg under profile Prof.",
        ),
        (
            "INVALID_KEY/Software",
            ValueError,
            "errors occured when parsing recipe for category Reg under profile Prof.",
        ),
        (
            "HKEY_CURRENT_USER",
            ValueError,
            "errors occured when parsing recipe for category Reg under profile Prof.",
        ),
        (
            "HKEY_CURRENT_USER/[bad",
            re.error,
            "errors occured when parsing recipe for category Reg under profile Prof.",
        ),
    ],
)
def test_registry_parent_path_errors_are_wrapped(
    capturing_output, fake_winreg, parent_path, exc_type, expected_message
):
    with pytest.raises(exc_type) as exc_info:
        RegistryCategory(
            "Prof",
            "Reg",
            True,
            True,
            False,
            True,
            parent_path,
            "include",
            [".*"],
            output=capturing_output,
        )
    assert str(exc_info.value) == expected_message


def test_reg_category_container_and_abstract_category(capturing_output, fake_winreg):
    fake_winreg.add_key("HKEY_CURRENT_USER", r"Software\Alias")
    cat = RegCategory(
        "Prof",
        "Reg",
        True,
        True,
        False,
        True,
        "HKEY_CURRENT_USER/Software/Alias",
        "include",
        [".*"],
        output=capturing_output,
    )
    assert isinstance(cat, RegistryCategory)
    assert str(cat) == "Prof Reg"
    assert repr(cat) == "RegistryCategory(profileName=Prof, categoryName=Reg)"
    with pytest.raises(TypeError):
        Category("Prof", "Cat", True, output=capturing_output)


# ---------------------------------------------------------------------------
# Profile.categories behavior
# ---------------------------------------------------------------------------
def test_profile_categories_consumes_caller_dict_type_key_in_place(
    capturing_output, tmp_path
):
    original = {
        "type": "file",
        "categoryName": "Cat",
        "enabled": True,
        "recursiveCopy": True,
        "silentReport": False,
        "parentSrcPaths": tmp_path,
        "filterType": "include",
        "filterPattern": [],
    }
    categories = [original]
    profile = Profile("P", categories, True, output=capturing_output)

    assert len(profile.categories) == 1
    category = profile.categories[0]
    assert isinstance(category, FileCategory)
    assert category.profile_name == "P"
    assert category.category_name == "Cat"
    assert category.output is capturing_output
    # The refactor copies category dicts and never mutates the caller's.
    assert "type" in original
    assert categories == [original]

    original["categoryName"] = "Changed"
    assert category.category_name == "Cat"
    assert profile.categories[0] is category

    # The original dict stays reusable because it was never mutated.
    profile2 = Profile("P2", [original], True, output=capturing_output)
    assert profile2.categories[0].category_name == "Changed"


def test_profile_categories_missing_type_raises_key_error(capturing_output):
    bad = {"categoryName": "Cat"}
    with pytest.raises(KeyError) as exc_info:
        Profile("P", [bad], True, output=capturing_output)
    assert exc_info.value.args == ("type",)
    assert bad == {"categoryName": "Cat"}


def test_profile_categories_invalid_type_message(capturing_output):
    with pytest.raises(ValueError) as exc_info:
        Profile(
            "P",
            [{"type": "bogus", "categoryName": "Cat"}],
            True,
            output=capturing_output,
        )
    assert str(exc_info.value) == "Invalid category type bogus for category Cat under Profile P."


def test_profile_strip_path_value_normalizes_legacy_key(capturing_output, fake_winreg):
    fake_winreg.add_key("HKEY_CURRENT_USER", r"Software\Alias")
    original = {
        "type": "registry",
        "categoryName": "Reg",
        "enabled": True,
        "recursiveCopy": True,
        "silentReport": False,
        "stripePathValue": True,
        "parentPaths": "HKEY_CURRENT_USER/Software/Alias",
        "filterType": "include",
        "filterPattern": [".*"],
    }
    profile = Profile("P", [original], True, output=capturing_output)
    category = profile.categories[0]
    assert isinstance(category, RegistryCategory)
    assert category.strip_path_value is True
    # The caller's dict is never mutated: legacy keys and "type" remain intact.
    assert original["stripePathValue"] is True
    assert "stripPathValue" not in original
    assert "type" in original

    # When both spellings are present, the canonical stripPathValue wins.
    both = {
        "type": "registry",
        "categoryName": "Reg",
        "enabled": True,
        "recursiveCopy": True,
        "silentReport": False,
        "stripePathValue": True,
        "stripPathValue": False,
        "parentPaths": "HKEY_CURRENT_USER/Software/Alias",
        "filterType": "include",
        "filterPattern": [".*"],
    }
    profile_both = Profile("P2", [both], True, output=capturing_output)
    assert profile_both.categories[0].strip_path_value is False


def test_profile_name_enabled_categories_messages(capturing_output):
    with pytest.raises(ValueError) as exc_info:
        Profile(123, [], True, output=capturing_output)
    assert str(exc_info.value) == "string value is expected for Profile name."

    with pytest.raises(ValueError) as exc_info:
        Profile("P", [], "yes", output=capturing_output)
    assert str(exc_info.value) == "bool value is expected from the enabled parameter."

    with pytest.raises(ValueError) as exc_info:
        Profile("P", {}, True, output=capturing_output)
    assert str(exc_info.value) == "list is expceted for categories under Profile P."
