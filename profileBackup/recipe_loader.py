"""Discover and load backup recipe modules on demand."""

import importlib
import sys
from pathlib import Path

import recipes as recipes_package

from .output import Output
from .profile import RecipeBook, collecting


def _recipe_stems() -> list[str]:
    package_dir = Path(recipes_package.__file__).parent
    stems = [
        path.stem
        for path in package_dir.glob("*.py")
        if not path.stem.startswith("_") and path.stem != "__init__"
    ]
    return sorted(stems, key=str.casefold)


def load_recipes(
    *,
    book: RecipeBook | None = None,
    output: Output | None = None,
) -> RecipeBook:
    """Import recipe modules under ``collecting(book, output)`` and return the book.

    Modules imported before this load began are reloaded so each load builds a
    fresh book with freshly constructed profiles; modules imported during the
    load itself (as recipe dependencies) are left as-is.
    """
    if book is None:
        book = RecipeBook()
    preloaded = set(sys.modules)
    with collecting(book, output):
        for stem in _recipe_stems():
            module_name = f"recipes.{stem}"
            if module_name in preloaded:
                importlib.reload(sys.modules[module_name])
            else:
                importlib.import_module(module_name)
    return book


__all__ = ["load_recipes"]
