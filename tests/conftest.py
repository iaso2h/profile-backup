"""Shared fixtures for the deterministic profile-backup test suite.

A fake ``winreg`` module is installed into ``sys.modules`` before any
``profileBackup`` module is imported, and an autouse fixture re-installs it for
every test.  No test can therefore reach the real Windows registry.
"""

from __future__ import annotations

import datetime
import importlib
import io
import itertools
import logging
import sys
import textwrap
import types
from pathlib import Path
from typing import Any, Iterator

import pytest
from rich.console import Console

# ---------------------------------------------------------------------------
# Real winreg constants are captured once, then the module is replaced.
# ---------------------------------------------------------------------------
try:  # pragma: no cover - only the Windows fallback path matters
    import winreg as _real_winreg

    _REAL_REG_CONSTANTS = {
        name: getattr(_real_winreg, name)
        for name in dir(_real_winreg)
        if name.startswith("REG_") and isinstance(getattr(_real_winreg, name), int)
    }
    _REAL_KEY_CONSTANTS = {
        name: getattr(_real_winreg, name)
        for name in dir(_real_winreg)
        if name.startswith("KEY_") and isinstance(getattr(_real_winreg, name), int)
    }
except ImportError:  # pragma: no cover - Windows-only test target
    _REAL_REG_CONSTANTS = {
        "REG_NONE": 0,
        "REG_SZ": 1,
        "REG_EXPAND_SZ": 2,
        "REG_BINARY": 3,
        "REG_DWORD": 4,
        "REG_DWORD_BIG_ENDIAN": 5,
        "REG_LINK": 6,
        "REG_MULTI_SZ": 7,
        "REG_RESOURCE_LIST": 8,
        "REG_FULL_RESOURCE_DESCRIPTOR": 9,
        "REG_RESOURCE_REQUIREMENTS_LIST": 10,
        "REG_QWORD": 11,
        "REG_QWORD_LITTLE_ENDIAN": 11,
    }
    _REAL_KEY_CONSTANTS = {
        "KEY_QUERY_VALUE": 0x0001,
        "KEY_SET_VALUE": 0x0002,
        "KEY_CREATE_SUB_KEY": 0x0004,
        "KEY_ENUMERATE_SUB_KEYS": 0x0008,
        "KEY_NOTIFY": 0x0010,
        "KEY_CREATE_LINK": 0x0020,
        "KEY_WOW64_64KEY": 0x0100,
        "KEY_WOW64_32KEY": 0x0200,
        "KEY_READ": 0x20019,
        "KEY_WRITE": 0x20006,
        "KEY_ALL_ACCESS": 0xF003F,
    }

HKEY_NAMES = (
    "HKEY_CLASSES_ROOT",
    "HKEY_CURRENT_USER",
    "HKEY_LOCAL_MACHINE",
    "HKEY_USERS",
    "HKEY_CURRENT_CONFIG",
    "HKEY_PERFORMANCE_DATA",
    "HKEY_DYN_DATA",
)


class FakeRegistryNode:
    """One registry key: case-insensitive children/values with ordered storage."""

    def __init__(self, name: str = "") -> None:
        self.name = name
        self.children: dict[str, FakeRegistryNode] = {}
        self.values: list[list[Any]] = []

    def find_child(self, name: str) -> tuple[str | None, "FakeRegistryNode | None"]:
        folded = name.casefold()
        for actual_name, node in self.children.items():
            if actual_name.casefold() == folded:
                return actual_name, node
        return None, None

    def ensure_child(self, name: str) -> "FakeRegistryNode":
        _, node = self.find_child(name)
        if node is not None:
            return node
        node = FakeRegistryNode(name)
        self.children[name] = node
        return node

    def find_value(self, name: str) -> tuple[int | None, list[Any] | None]:
        folded = name.casefold()
        for index, entry in enumerate(self.values):
            if entry[0].casefold() == folded:
                return index, entry
        return None, None

    def set_value(self, name: str, data: Any, value_type: int) -> None:
        index, _ = self.find_value(name)
        if index is None:
            self.values.append([name, data, value_type])
        else:
            self.values[index] = [name, data, value_type]


class FakeHKey:
    """Handle returned by the fake ``OpenKey``."""

    def __init__(
        self,
        registry: "FakeWinregModule",
        root: str,
        path: tuple[str, ...],
        node: FakeRegistryNode,
    ) -> None:
        self.registry = registry
        self.root = root
        self.path = path
        self.node = node
        self.closed = False

    @property
    def canonical(self) -> str:
        if not self.path:
            return self.root
        return "\\".join((self.root, *self.path))

    def __enter__(self) -> "FakeHKey":
        return self

    def __exit__(self, *exc_info: Any) -> bool:
        self.closed = True
        return False

    def __repr__(self) -> str:  # pragma: no cover - debugging aid
        return f"FakeHKey({self.canonical!r})"


class FakeWinregModule(types.ModuleType):
    """A deterministic, in-memory stand-in for the Windows ``winreg`` module."""

    def __init__(self, reg_constants: dict[str, int], key_constants: dict[str, int]) -> None:
        super().__init__("winreg")
        for name, value in reg_constants.items():
            setattr(self, name, value)
        for name, value in key_constants.items():
            setattr(self, name, value)
        for name in HKEY_NAMES:
            setattr(self, name, name)
        self.HKEYType = FakeHKey
        self.roots: dict[str, FakeRegistryNode] = {}
        self.reset()

    # -- test bookkeeping -------------------------------------------------
    def reset(self) -> None:
        self.roots = {name: FakeRegistryNode(name) for name in HKEY_NAMES}
        self.open_key_calls: list[tuple[str, str]] = []
        self.open_key_errors: dict[str, Any] = {}
        self.query_errors: dict[tuple[str, str], Any] = {}
        self.enum_key_calls = 0
        self.enum_value_calls = 0
        self.query_calls = 0

    def clear_calls(self) -> None:
        self.open_key_calls = []
        self.enum_key_calls = 0
        self.enum_value_calls = 0
        self.query_calls = 0

    def fail_on_open(self, full_path: str, exc: Any) -> None:
        self.open_key_errors[full_path.casefold()] = exc

    def fail_on_query(self, full_path: str, value_name: str, exc: Any) -> None:
        self.query_errors[(full_path.casefold(), value_name.casefold())] = exc

    # -- tree builder helpers --------------------------------------------
    def _root_node(self, root: str) -> FakeRegistryNode:
        try:
            return self.roots[root]
        except KeyError:
            raise FileNotFoundError(2, "The system cannot find the file specified.") from None

    @staticmethod
    def _builder_parts(path: str) -> list[str]:
        return [part for part in str(path).split("\\") if part != ""]

    def add_key(self, root: str, path: str = "") -> FakeHKey:
        node = self._root_node(root)
        actual: list[str] = []
        for component in self._builder_parts(path):
            node = node.ensure_child(component)
            actual.append(node.name)
        return FakeHKey(self, root, tuple(actual), node)

    def set_value(
        self, root: str, path: str, name: str, data: Any, value_type: int
    ) -> None:
        handle = self.add_key(root, path)
        handle.node.set_value(name, data, value_type)

    def add_values(
        self, root: str, path: str, values: list[tuple[str, Any, int]]
    ) -> None:
        handle = self.add_key(root, path)
        for name, data, value_type in values:
            handle.node.set_value(name, data, value_type)

    # -- winreg API -------------------------------------------------------
    def _resolve_key(self, key: Any) -> tuple[str, tuple[str, ...], FakeRegistryNode]:
        if isinstance(key, FakeHKey):
            return key.root, key.path, key.node
        if isinstance(key, str) and key in self.roots:
            return key, (), self.roots[key]
        raise FileNotFoundError(2, "The system cannot find the file specified.")

    @staticmethod
    def _open_parts(sub_key: str | None) -> list[str]:
        if sub_key is None or sub_key == "":
            return []
        parts = str(sub_key).split("\\")
        while parts and parts[-1] == "":
            parts.pop()
        if any(part == "" for part in parts):
            raise FileNotFoundError(2, "The system cannot find the file specified.")
        return parts

    @staticmethod
    def _canonical(root: str, path: tuple[str, ...] | list[str]) -> str:
        if not path:
            return root
        return "\\".join((root, *path))

    def OpenKey(  # noqa: N802 - winreg API name
        self, key: Any, sub_key: str | None, reserved: int = 0, access: int = 0x20019
    ) -> FakeHKey:
        root, parent_path, node = self._resolve_key(key)
        parent_canonical = self._canonical(root, parent_path)
        self.open_key_calls.append((parent_canonical, "" if sub_key is None else str(sub_key)))
        parts = self._open_parts(sub_key)
        actual_path: list[str] = list(parent_path)
        for component in parts:
            actual_name, child = node.find_child(component)
            if child is None:
                raise FileNotFoundError(2, "The system cannot find the file specified.")
            actual_path.append(actual_name)  # type: ignore[arg-type]
            node = child
        canonical_input = self._canonical(root, list(parent_path) + parts)
        canonical_actual = self._canonical(root, actual_path)
        for candidate in (canonical_input, canonical_actual):
            error = self.open_key_errors.get(candidate.casefold())
            if error is not None:
                raise error() if isinstance(error, type) else error
        return FakeHKey(self, root, tuple(actual_path), node)

    def EnumKey(self, key: Any, index: int) -> str:  # noqa: N802 - winreg API name
        self.enum_key_calls += 1
        _, _, node = self._resolve_key(key)
        names = list(node.children.keys())
        if index < 0 or index >= len(names):
            raise OSError(259, "No more data is available")
        return names[index]

    def EnumValue(self, key: Any, index: int) -> tuple[str, Any, int]:  # noqa: N802
        self.enum_value_calls += 1
        _, _, node = self._resolve_key(key)
        if index < 0 or index >= len(node.values):
            raise OSError(259, "No more data is available")
        name, data, value_type = node.values[index]
        return name, data, value_type

    def QueryValueEx(  # noqa: N802 - winreg API name
        self, key: Any, value_name: str
    ) -> tuple[Any, int]:
        self.query_calls += 1
        root, path, node = self._resolve_key(key)
        canonical = self._canonical(root, path)
        error = self.query_errors.get((canonical.casefold(), value_name.casefold()))
        if error is not None:
            raise error() if isinstance(error, type) else error
        _, entry = node.find_value(value_name)
        if entry is None:
            raise FileNotFoundError(2, "The system cannot find the file specified.")
        return entry[1], entry[2]

    def CloseKey(self, key: Any) -> None:  # noqa: N802 - winreg API name
        if isinstance(key, FakeHKey):
            key.closed = True


FAKE_WINREG = FakeWinregModule(_REAL_REG_CONSTANTS, _REAL_KEY_CONSTANTS)
# Install before any profileBackup module can be imported.
sys.modules["winreg"] = FAKE_WINREG


# ---------------------------------------------------------------------------
# Autouse isolation fixtures
# ---------------------------------------------------------------------------
@pytest.fixture(autouse=True)
def fake_winreg(monkeypatch: pytest.MonkeyPatch) -> Iterator[FakeWinregModule]:
    """Reset the fake registry and make sure every module sees it."""
    FAKE_WINREG.reset()
    monkeypatch.setitem(sys.modules, "winreg", FAKE_WINREG)
    from profileBackup import reg_format, winreg_utils

    monkeypatch.setattr(winreg_utils, "winreg", FAKE_WINREG)
    monkeypatch.setattr(reg_format, "winreg", FAKE_WINREG)
    yield FAKE_WINREG


@pytest.fixture(autouse=True)
def isolate_env(tmp_path: Path, monkeypatch: pytest.MonkeyPatch) -> None:
    """Keep recipes away from the real user profile and AppData folders."""
    env_root = tmp_path / "isolated_env"
    env_root.mkdir(parents=True, exist_ok=True)
    user_home = env_root / "User"
    user_home.mkdir(parents=True, exist_ok=True)
    appdata = env_root / "AppData" / "Roaming"
    localappdata = env_root / "AppData" / "Local"
    localappdata.mkdir(parents=True, exist_ok=True)
    appdata.mkdir(parents=True, exist_ok=True)
    monkeypatch.setenv("USERPROFILE", str(user_home))
    monkeypatch.setenv("HOME", str(user_home))
    monkeypatch.setenv("APPDATA", str(appdata))
    monkeypatch.setenv("LOCALAPPDATA", str(localappdata))
    monkeypatch.setenv("PROGRAMDATA", str(env_root / "ProgramData"))
    monkeypatch.setenv("TEMP", str(env_root / "Temp"))
    monkeypatch.setenv("TMP", str(env_root / "Temp"))


@pytest.fixture(autouse=True)
def _clean_profile_logger() -> Iterator[None]:
    """Detach any logging handlers that a failing test may have left behind."""
    yield
    logger = logging.getLogger("profileBackup")
    for handler in list(logger.handlers):
        logger.removeHandler(handler)
        try:
            handler.close()
        except Exception:
            pass


# ---------------------------------------------------------------------------
# Output / session fixtures
# ---------------------------------------------------------------------------
FIXED_NOW = datetime.datetime(2026, 5, 7, 8, 3, 9)
FIXED_TIMESTAMP = "[5/07 08:03:09]"


@pytest.fixture
def fixed_clock():
    return lambda: FIXED_NOW


@pytest.fixture
def fixed_timestamp() -> str:
    return FIXED_TIMESTAMP


@pytest.fixture
def make_output(fixed_clock):
    """Factory for capturing Output objects backed by a StringIO rich Console."""
    from profileBackup.output import Output

    created: list[Output] = []

    def factory(
        *,
        silent: bool = False,
        export_log: bool = False,
        log_path: Any = None,
        clock: Any = None,
    ):
        stream = io.StringIO()
        console = Console(
            file=stream,
            force_terminal=False,
            color_system=None,
            width=20000,
            soft_wrap=True,
        )
        output = Output(
            console=console,
            clock=clock if clock is not None else fixed_clock,
            silent=silent,
            export_log=export_log,
            log_path=log_path,
        )
        created.append(output)
        return output

    yield factory
    for output in created:
        output.close()


@pytest.fixture
def capturing_output(make_output):
    return make_output()


@pytest.fixture
def session(tmp_path: Path, capturing_output):
    from profileBackup.config import BackupConfig
    from profileBackup.session import BackupSession

    return BackupSession(
        config=BackupConfig(
            cwd=tmp_path,
            dest_path=tmp_path / "Profiles",
            log_path=tmp_path / "log.yaml",
            # Deterministic tests: username anonymization is covered explicitly.
            anonymize_username=None,
        ),
        output=capturing_output,
    )


# ---------------------------------------------------------------------------
# Registry tree builder
# ---------------------------------------------------------------------------
@pytest.fixture
def build_registry(fake_winreg: FakeWinregModule):
    """Build a fake registry tree.

    ``tree`` is a dict mapping subkey names to node specs.  A node spec is
    either a list of ``(name, data, type)`` value tuples or a dict with an
    optional ``"__values__"`` list plus child nodes keyed by subkey name.
    """

    def build(root: str, tree: dict[str, Any]) -> None:
        def walk(path: str, spec: Any) -> None:
            if isinstance(spec, list):
                values, children = spec, {}
            else:
                values = spec.get("__values__", [])
                children = {k: v for k, v in spec.items() if k != "__values__"}
            fake_winreg.add_key(root, path)
            for name, data, value_type in values:
                fake_winreg.set_value(root, path, name, data, value_type)
            for child_name, child_spec in children.items():
                child_path = f"{path}\\{child_name}" if path else child_name
                walk(child_path, child_spec)

        walk("", tree)

    return build


# ---------------------------------------------------------------------------
# Temporary recipe package builder
# ---------------------------------------------------------------------------
@pytest.fixture
def temp_recipe_package(tmp_path: Path, monkeypatch: pytest.MonkeyPatch):
    """Create a temporary ``recipes`` package that load_recipes() can import."""

    def remove_recipe_modules() -> None:
        for name in [
            name
            for name in list(sys.modules)
            if name == "recipes" or name.startswith("recipes.")
        ]:
            del sys.modules[name]
        importlib.invalidate_caches()

    saved_modules = {
        name: module
        for name, module in sys.modules.items()
        if name == "recipes" or name.startswith("recipes.")
    }
    remove_recipe_modules()
    counter = itertools.count()

    def factory(
        modules: dict[str, str], *, init_source: str = "", extra_files: dict[str, str] | None = None
    ) -> Path:
        remove_recipe_modules()
        package_root = tmp_path / f"recipe_pkg_{next(counter)}"
        package_dir = package_root / "recipes"
        package_dir.mkdir(parents=True)
        (package_dir / "__init__.py").write_text(init_source, encoding="utf-8")
        for stem, source in modules.items():
            file_stem = stem[:-3] if stem.endswith(".py") else stem
            (package_dir / f"{file_stem}.py").write_text(
                textwrap.dedent(source), encoding="utf-8"
            )
        for relative_name, content in (extra_files or {}).items():
            file_path = package_dir / relative_name
            file_path.parent.mkdir(parents=True, exist_ok=True)
            file_path.write_text(textwrap.dedent(content), encoding="utf-8")

        monkeypatch.syspath_prepend(str(package_root))
        importlib.invalidate_caches()
        package = importlib.import_module("recipes")
        from profileBackup import recipe_loader

        monkeypatch.setattr(recipe_loader, "recipes_package", package)
        return package_dir

    yield factory

    def restore_recipe_modules() -> None:
        for name in [
            name
            for name in list(sys.modules)
            if name == "recipes" or name.startswith("recipes.")
        ]:
            del sys.modules[name]
        sys.modules.update(saved_modules)
        importlib.invalidate_caches()

    restore_recipe_modules()
