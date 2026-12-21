"""Shared descriptor, validators, and base class for backup categories."""

from __future__ import annotations

from abc import ABC, abstractmethod
from collections.abc import Callable
from typing import TYPE_CHECKING, Any

from .output import Output

if TYPE_CHECKING:
    from .session import BackupSession

_SKIP = object()

MessageFactory = Callable[[Any, Any], str]


def _constant_message(message: str) -> MessageFactory:
    def factory(obj: Any, value: Any) -> str:
        return message

    return factory


def _profile_message(template: str) -> MessageFactory:
    def factory(obj: Any, value: Any) -> str:
        return template.format(profile=getattr(obj, "profile_name", value))

    return factory


def _category_message(template: str) -> MessageFactory:
    def factory(obj: Any, value: Any) -> str:
        return template.format(cat=obj.category_name, prof=obj.profile_name)

    return factory


def _resolve_message(message_factory: MessageFactory | str, obj: Any, value: Any) -> str:
    return message_factory(obj, value) if callable(message_factory) else str(message_factory)


class Validated:
    """Data descriptor that validates values before storing them as ``_<name>``."""

    def __init__(self, validator: Callable[[Any, Any], Any]) -> None:
        self.validator = validator
        self.name = ""
        self.storage_name = ""

    def __set_name__(self, owner: type, name: str) -> None:
        self.name = name
        self.storage_name = f"_{name}"

    def __get__(self, obj: Any, objtype: type | None = None) -> Any:
        if obj is None:
            return self
        return getattr(obj, self.storage_name)

    def __set__(self, obj: Any, value: Any) -> None:
        result = self.validator(obj, value)
        if result is not _SKIP:
            setattr(obj, self.storage_name, result)


def bool_validator(message_factory: MessageFactory | str) -> Callable[[Any, Any], Any]:
    """Return a validator accepting only bool values."""

    def validate(obj: Any, value: Any) -> Any:
        if not isinstance(value, bool):
            raise ValueError(_resolve_message(message_factory, obj, value))
        return value

    return validate


def str_validator(message_factory: MessageFactory | str) -> Callable[[Any, Any], Any]:
    """Return a validator accepting only str values."""

    def validate(obj: Any, value: Any) -> Any:
        if not isinstance(value, str):
            raise ValueError(_resolve_message(message_factory, obj, value))
        return value

    return validate


def list_validator(message_factory: MessageFactory | str) -> Callable[[Any, Any], Any]:
    """Return a validator accepting only list values."""

    def validate(obj: Any, value: Any) -> Any:
        if not isinstance(value, list):
            raise ValueError(_resolve_message(message_factory, obj, value))
        return value

    return validate


def callable_validator(message_factory: MessageFactory | str) -> Callable[[Any, Any], Any]:
    """Return a validator accepting only callable values."""

    def validate(obj: Any, value: Any) -> Any:
        if not isinstance(value, Callable):
            raise ValueError(_resolve_message(message_factory, obj, value))
        return value

    return validate


validate_profile_name = str_validator(
    _constant_message("string value is expected for Profile name.")
)
validate_enabled = bool_validator(
    _constant_message("bool value is expected from the enabled parameter.")
)
validate_categories = list_validator(
    _profile_message("list is expceted for categories under Profile {profile}.")
)
_CATEGORY_NAME_MESSAGE_TEMPLATE = (
    "string value is expected from the categoryName parameter for category {cat} under profile {prof}."
)


def validate_category_name(obj: Any, value: Any) -> str:
    """Validate a category name, falling back to the incoming value in the message."""
    if not isinstance(value, str):
        category_name = getattr(obj, "category_name", value)
        raise ValueError(
            _CATEGORY_NAME_MESSAGE_TEMPLATE.format(
                cat=category_name, prof=obj.profile_name
            )
        )
    return value


validate_recursive_copy = bool_validator(
    _category_message(
        "bool value is expected from the recursiveCopy parameter for category {cat} under configuration {prof}."
    )
)
validate_silent_report = bool_validator(
    _category_message(
        "bool is expected from the silentReport parameter for category {cat} under profile {prof}."
    )
)
validate_strip_path_value = bool_validator(
    _category_message(
        "bool is expected from the stripePathValue parameter for category {cat} under profile {prof}."
    )
)
_FILTER_TYPE_STR_MESSAGE = _category_message(
    "string is expected from the filterType parameter for category {cat} under profile {prof}."
)
_FILTER_TYPE_VALUE_MESSAGE = _category_message(
    "filterType parameter must be either 'include' or 'exclude' for category {cat} under profile {prof}."
)


def validate_filter_type(obj: Any, value: Any) -> str:
    """Validate that value is the string 'include' or 'exclude'."""
    if not isinstance(value, str):
        raise ValueError(_FILTER_TYPE_STR_MESSAGE(obj, value))
    if value != "include" and value != "exclude":
        raise ValueError(_FILTER_TYPE_VALUE_MESSAGE(obj, value))
    return value


_default_output: Output | None = None


def _get_default_output() -> Output:
    """Return the lazily created shared fallback Output instance."""
    global _default_output
    if _default_output is None:
        _default_output = Output()
    return _default_output


class Category(ABC):
    """Abstract base class shared by file and registry backup categories."""

    profile_name = Validated(validate_profile_name)
    category_name = Validated(validate_category_name)
    enabled = Validated(validate_enabled)
    recursive_copy = Validated(validate_recursive_copy)
    silent_report = Validated(validate_silent_report)
    filter_type = Validated(validate_filter_type)

    backup_count: int = 0
    backup_size: int = 0
    output: Output

    def __init__(
        self,
        profileName: str,
        categoryName: str,
        enabled: bool,
        *,
        output: Output | None = None,
        **kwargs: Any,
    ) -> None:
        """Set identity fields and output, then assign subclass fields in order when enabled."""
        self.backup_count = 0
        self.backup_size = 0
        self.profile_name = profileName
        self.category_name = categoryName
        self.enabled = enabled
        self.output: Output = output if output is not None else _get_default_output()
        if not self.enabled:
            return
        for field_name, value in kwargs.items():
            setattr(self, field_name, value)

    def __str__(self) -> str:
        return f"{self.profile_name} {self.category_name}"

    def __repr__(self) -> str:
        return f"{type(self).__name__}(profileName={self.profile_name}, categoryName={self.category_name})"

    @abstractmethod
    def backup(self, session: BackupSession, buffer: list[str]) -> list[str]:
        """Back up this category and return the report buffer."""


__all__ = [
    "_SKIP",
    "Validated",
    "Category",
    "bool_validator",
    "str_validator",
    "list_validator",
    "callable_validator",
    "validate_profile_name",
    "validate_enabled",
    "validate_categories",
    "validate_category_name",
    "validate_recursive_copy",
    "validate_silent_report",
    "validate_strip_path_value",
    "validate_filter_type",
]
