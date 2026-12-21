"""Backup profiles, the recipe book they register into, and the collection context."""

from __future__ import annotations

from contextlib import contextmanager
from contextvars import ContextVar
from typing import Iterator

from .category import Category
from .file_category import FileCategory
from .output import Output
from .reg_category import RegCategory
from .session import BackupSession

_ACTIVE: ContextVar[tuple[RecipeBook, Output] | None] = ContextVar(
    "profile_backup_collecting", default=None
)


class RecipeBook:
    """Ordered collection of profiles keyed by profile name; the first registration wins."""

    def __init__(self) -> None:
        self._profiles: dict[str, Profile] = {}

    def register(self, profile: Profile) -> None:
        """Store profile under its name unless that name is already registered."""
        if profile.profile_name not in self._profiles:
            self._profiles[profile.profile_name] = profile

    @property
    def profiles(self) -> list[Profile]:
        """Return registered profiles in registration order."""
        return list(self._profiles.values())

    def enabled_names(self) -> list[str]:
        """Return names of registered enabled profiles in registration order."""
        return [name for name, profile in self._profiles.items() if profile.enabled]

    def __getitem__(self, name: str) -> Profile:
        return self._profiles[name]

    def __contains__(self, name: object) -> bool:
        return name in self._profiles

    def __len__(self) -> int:
        return len(self._profiles)


@contextmanager
def collecting(book: RecipeBook, output: Output | None = None) -> Iterator[RecipeBook]:
    """Route profiles created inside the block into book, sharing output when given."""
    token = _ACTIVE.set((book, output if output is not None else Output()))
    try:
        yield book
    finally:
        _ACTIVE.reset(token)


class Profile:
    """A named group of file and registry backup categories.

    Enabled profiles constructed inside ``collecting()`` register with the
    active :class:`RecipeBook`; outside it, construction is unregistered.
    """

    def __init__(
        self,
        profileName: str,
        categories: list[dict],
        enabled: bool,
        *,
        output: Output | None = None,
    ) -> None:
        self.backup_count = 0
        self.backup_size = 0

        active = _ACTIVE.get()
        if output is None and active is not None:
            output = active[1]
        self._output = output if output is not None else Output()

        self.profile_name = profileName
        self.categories = categories
        self.enabled = enabled

        if active is not None and self.enabled:
            active[0].register(self)

    def __str__(self) -> str:
        return f"{self.profile_name}"

    def __repr__(self) -> str:
        return f"{type(self).__name__}(profileName={self.profile_name})"

    @property
    def profile_name(self) -> str:
        return self._profile_name

    @profile_name.setter
    def profile_name(self, val: str) -> None:
        if not isinstance(val, str):
            raise ValueError("string value is expected for Profile name.")
        self._profile_name = val

    @property
    def enabled(self) -> bool:
        return self._enabled

    @enabled.setter
    def enabled(self, val: bool) -> None:
        if not isinstance(val, bool):
            raise ValueError("bool value is expected from the enabled parameter.")
        self._enabled = val

    @property
    def categories(self) -> list[Category]:
        return self._categories

    @categories.setter
    def categories(self, val: list[dict]) -> None:
        if not isinstance(val, list):
            raise ValueError(f"list is expceted for categories under Profile {self.profile_name}.")

        self._categories: list[Category] = []
        for category_args in val:
            args = dict(category_args)
            if "stripePathValue" in args:
                # Legacy recipe spelling; the canonical key wins when both are present.
                args.setdefault("stripPathValue", args.pop("stripePathValue"))
            category_type = args.pop("type")
            if category_type == "file":
                category = FileCategory(profileName=self.profile_name, output=self._output, **args)
            elif category_type == "registry":
                category = RegCategory(profileName=self.profile_name, output=self._output, **args)
            else:
                # raise error for invalid category type
                raise ValueError(
                    f'Invalid category type {category_type} for category {args["categoryName"]} under Profile {self.profile_name}.'
                )
            self._categories.append(category)

    @property
    def output(self) -> Output:
        """Output sink shared with this profile's categories."""
        return self._output

    def backup(self, session: BackupSession, buffer: list[str]) -> list[str]:
        """Back up every enabled category, accumulating counts and sizes into this profile."""
        for category in self.categories:
            if not category.enabled:
                continue
            buffer = category.backup(session, buffer)
            self.backup_count += category.backup_count
            self.backup_size += category.backup_size
        return buffer


__all__ = ["Profile", "RecipeBook", "collecting"]
