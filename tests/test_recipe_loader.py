"""Tests for profileBackup.recipe_loader, temp recipe packages, and real recipes."""

from __future__ import annotations

import importlib
import os
import shutil
import sys
from pathlib import Path

import pytest

from profileBackup.profile import RecipeBook
from profileBackup.recipe_loader import _recipe_stems, load_recipes
from recipes import _autodesk

REAL_EXPECTED_PROFILES = [
    "3ds Max",
    "AutoCAD",
    "ByondCompare",
    "Blender",
    "Creo Parametric",
    "eDrawings",
    "Everything",
    "Foxit PDF Editor",
    "FreeCAD",
    "Git",
    "GoldenDict",
    "Idea",
    "Inventor",
    "Kate",
    "Marktext",
    "MPV",
    "XnViewMP",
    "obsidian",
    "Photoshop",
    "PixPin",
    "Powershell",
    "PowerToys",
    "Rhinoceros",
    "Starship",
    "StartAllBack",
    "TubesT",
    "Typora",
    "Wezterm",
    "ZWCAD",
]


def _profile_source(profile_name: str) -> str:
    return (
        "from profileBackup.backup import Profile\n"
        f"profile = Profile(profileName={profile_name!r}, enabled=True, categories=[])\n"
    )


def test_load_recipes_sorted_casefold_and_skips_underscore_modules(
    temp_recipe_package, capturing_output
):
    package_dir = temp_recipe_package(
        {
            "Zeta.py": _profile_source("Zeta"),
            "alpha.py": _profile_source("alpha"),
            "Beta.py": _profile_source("Beta"),
            "_hidden.py": 'raise AssertionError("underscore module must not be imported")\n',
        },
        init_source="INIT_MARKER = True\n",
    )
    assert importlib.import_module("recipes").INIT_MARKER is True
    assert _recipe_stems() == ["alpha", "Beta", "Zeta"]

    book = load_recipes(output=capturing_output)

    assert isinstance(book, RecipeBook)
    assert [profile.profile_name for profile in book.profiles] == [
        "alpha",
        "Beta",
        "Zeta",
    ]
    assert book.enabled_names() == ["alpha", "Beta", "Zeta"]
    assert "recipes._hidden" not in sys.modules
    assert all(
        profile.output is capturing_output for profile in book.profiles
    )
    assert package_dir.exists()


def test_load_recipes_duplicate_names_first_defined_wins(
    temp_recipe_package, capturing_output
):
    temp_recipe_package(
        {
            "a_first.py": _profile_source("Duplicate"),
            "b_second.py": _profile_source("Duplicate"),
        }
    )
    book = load_recipes(output=capturing_output)

    assert len(book) == 1
    assert book["Duplicate"] is sys.modules["recipes.a_first"].profile
    assert book["Duplicate"] is not sys.modules["recipes.b_second"].profile


def test_load_recipes_reloads_modules_for_each_fresh_load(
    temp_recipe_package, capturing_output
):
    package_dir = temp_recipe_package({"mod.py": _profile_source("First")})
    first_book = load_recipes(book=RecipeBook(), output=capturing_output)
    module_obj = sys.modules["recipes.mod"]
    first_profile = first_book["First"]
    assert first_book.enabled_names() == ["First"]

    # Rewrite the module with a different size so bytecode caching cannot mask it.
    (package_dir / "mod.py").write_text(
        _profile_source("Second"), encoding="utf-8"
    )
    shutil.rmtree(package_dir / "__pycache__", ignore_errors=True)

    # Reload semantics: an already-imported module is re-executed, so a fresh
    # load sees the new source and builds fresh profiles.
    second_book = load_recipes(book=RecipeBook(), output=capturing_output)
    assert second_book.enabled_names() == ["Second"]
    assert second_book["Second"] is not first_profile
    assert sys.modules["recipes.mod"] is module_obj
    assert module_obj.profile.profile_name == "Second"

    # Loading again into a book that already has the name keeps the first object.
    existing = second_book["Second"]
    third_book = load_recipes(book=second_book, output=capturing_output)
    assert third_book is second_book
    assert third_book["Second"] is existing


def test_load_recipes_error_propagation_stops_loading(
    temp_recipe_package, capturing_output
):
    temp_recipe_package(
        {
            "aaa_raise.py": 'raise RuntimeError("boom")\n',
            "zzz_ok.py": _profile_source("NeverLoaded"),
        }
    )
    with pytest.raises(RuntimeError, match="boom"):
        load_recipes(output=capturing_output)
    assert "recipes.zzz_ok" not in sys.modules


def test_load_recipes_dependency_import_executes_each_module_once(
    temp_recipe_package, capturing_output
):
    package_dir = temp_recipe_package(
        {
            "a_first.py": (
                "import importlib\n"
                "from pathlib import Path\n"
                "importlib.import_module('recipes.b_dep')\n"
                "Path(__file__).with_name('events.txt').open('a').write('A')\n"
                + _profile_source("A")
            ),
            "b_dep.py": (
                "from pathlib import Path\n"
                "Path(__file__).with_name('events.txt').open('a').write('B')\n"
                + _profile_source("B")
            ),
        }
    )

    book = load_recipes(output=capturing_output)

    assert (package_dir / "events.txt").read_text(encoding="utf-8") == "BA"
    assert book.enabled_names() == ["B", "A"]


def test_load_recipes_uses_given_book_and_returns_it(
    temp_recipe_package, capturing_output
):
    temp_recipe_package({"one.py": _profile_source("One")})
    book = RecipeBook()
    result = load_recipes(book=book, output=capturing_output)
    assert result is book
    assert book.enabled_names() == ["One"]


def test_load_recipes_reloads_pre_imported_modules_for_fresh_books(
    temp_recipe_package, capturing_output
):
    package_dir = temp_recipe_package({"pre_mod.py": _profile_source("Pre")})
    marker = package_dir / "pre_mod.py"
    marker.write_text(
        "import pathlib\n"
        "pathlib.Path(__file__).with_name('runs.txt').open('a').write('x')\n"
        + _profile_source("Pre"),
        encoding="utf-8",
    )
    module = importlib.import_module("recipes.pre_mod")
    first_profile = module.profile

    book = load_recipes(output=capturing_output)

    assert book.enabled_names() == ["Pre"]
    # Reload semantics: a fresh Profile instance is registered for the new book.
    assert book["Pre"] is module.profile
    assert book["Pre"] is not first_profile
    runs = package_dir / "runs.txt"
    assert runs.read_text(encoding="utf-8") == "xx"


# ---------------------------------------------------------------------------
# Shared Autodesk helpers
# ---------------------------------------------------------------------------
def test_autodesk_tables_and_lookup_quirks():
    assert len(_autodesk.AUTODESK_LOCALES) == 14
    assert len(_autodesk.AUTOCAD_RELEASES) == 34
    assert len(_autodesk.INVENTOR_RELEASES) == 30
    assert (2002, "R15.0a") in _autodesk.AUTOCAD_RELEASES
    assert all(year != "2000i" for year, _ in _autodesk.AUTOCAD_RELEASES)

    assert _autodesk.internal_release_number_to_year("R15.0a") == "2002"
    assert _autodesk.internal_release_number_to_year("R25.0") == "2025"
    assert _autodesk.internal_release_number_to_year("unknown") == ""
    assert (
        _autodesk.internal_release_number_to_year(
            "X", [(1999, "X"), (2000, "X")]
        )
        == "1999"
    )

    assert _autodesk.internal_language_code_to_name("409") == "ENU"
    assert _autodesk.internal_language_code_to_name("804") == "CHS"
    assert _autodesk.internal_language_code_to_name("040C") == "FRA"
    assert _autodesk.internal_language_code_to_name("999") == ""
    assert _autodesk.internal_language_code_to_name("enu") == ""


def test_autodesk_release_name_helpers():
    assert (
        _autodesk.autocad_release_name(r"Software\Autodesk\AutoCAD\R24.3\ACAD-7101:804")
        == "2024_AutoCAD_CHS"
    )
    assert (
        _autodesk.autocad_release_name(r"Software\Autodesk\AutoCAD\R24.3\ACAD-7101:409")
        == "2024_AutoCAD_ENU"
    )
    assert (
        _autodesk.autocad_release_name(r"Software\Autodesk\AutoCAD\R99.9\ACAD-1:409")
        == "_AutoCAD_ENU"
    )
    assert (
        _autodesk.autocad_release_name(r"Software\Autodesk\AutoCAD\R24.3\ACAD-7101:999")
        == "2024_"
    )
    with pytest.raises(ValueError):
        _autodesk.autocad_release_name(r"Software\Autodesk\AutoCAD\R24.3\NoLocale")

    # Preserved quirk: Inventor lookup always misses and returns "Inventor".
    assert (
        _autodesk.inventor_release_name(r"Software\Autodesk\Inventor\RegistryVersion23")
        == "Inventor"
    )
    assert _autodesk.inventor_release_name(r"Software\Autodesk\Inventor\Other") == "Inventor"


# ---------------------------------------------------------------------------
# Smoke test of the real recipes package under the fake registry and env isolation
# ---------------------------------------------------------------------------
def _path_is_within(path, root) -> bool:
    try:
        resolved_path = os.path.normcase(os.path.abspath(str(path)))
        resolved_root = os.path.normcase(os.path.abspath(str(root)))
        return os.path.commonpath([resolved_path, resolved_root]) == resolved_root
    except ValueError:
        return False


@pytest.mark.filterwarnings("ignore::SyntaxWarning")
def test_real_recipes_load_under_fake_registry(
    fake_winreg, capturing_output, tmp_path, monkeypatch
):
    assert str(Path.home()).startswith(str(tmp_path))

    # Keep the smoke test away from real drive mounts and real user folders.
    repo_root = Path(__file__).resolve().parents[1]
    allowed_roots = (tmp_path, repo_root)
    real_exists = Path.exists
    real_is_dir = Path.is_dir
    real_is_file = Path.is_file
    real_glob = Path.glob

    def allowed(path: Path) -> bool:
        return any(_path_is_within(path, root) for root in allowed_roots)

    def patched_exists(self):
        return real_exists(self) if allowed(self) else False

    def patched_is_dir(self):
        return real_is_dir(self) if allowed(self) else False

    def patched_is_file(self):
        return real_is_file(self) if allowed(self) else False

    def patched_glob(self, pattern, *args, **kwargs):
        if allowed(self):
            return real_glob(self, pattern, *args, **kwargs)
        return (path for path in ())

    monkeypatch.setattr(Path, "exists", patched_exists)
    monkeypatch.setattr(Path, "is_dir", patched_is_dir)
    monkeypatch.setattr(Path, "is_file", patched_is_file)
    monkeypatch.setattr(Path, "glob", patched_glob)

    book = load_recipes(output=capturing_output)

    names = [profile.profile_name for profile in book.profiles]
    assert names == REAL_EXPECTED_PROFILES
    assert len(names) == len(set(names)) == 29
    assert "Starship" in names  # starship.py registers under its own fixed name
    assert "Idea" in names
    assert "demoBackup" not in names  # underscore-prefixed demo module is skipped
    assert "recipes._demo" not in sys.modules
    assert "recipes._autodesk" in sys.modules  # imported by autocad/inventor
    assert book.enabled_names() == names

    # The real recipes package was eagerly imported at module import time; the
    # cached modules are re-used here rather than re-executing registry queries.
    assert "recipes.autocad" in sys.modules
    assert "recipes.idea" in sys.modules
    assert "recipes.starship" in sys.modules
    assert "recipes._demo" not in sys.modules

    # Thin recipe callbacks delegate to the shared helper quirks.
    autocad_module = sys.modules["recipes.autocad"]
    inventor_module = sys.modules["recipes.inventor"]
    assert (
        autocad_module.getReleaseVersion(
            r"Software\Autodesk\AutoCAD\R24.3\ACAD-7101:804"
        )
        == "2024_AutoCAD_CHS"
    )
    assert (
        inventor_module.getReleaseVersion(
            r"Software\Autodesk\Inventor\RegistryVersion23"
        )
        == "Inventor"
    )

    # Loading again reloads modules and produces the same deterministic order.
    second_book = load_recipes(output=capturing_output)
    assert [profile.profile_name for profile in second_book.profiles] == names
