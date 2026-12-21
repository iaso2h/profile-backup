"""Create a shadow tree mirroring the structure of a target directory."""

import os
from pathlib import Path


def touch(path: Path) -> None:
    """Create an empty file if missing and refresh its timestamps."""
    with open(path, "a"):
        os.utime(path, None)


def shadow_tree(dst_dir: Path, target_dir: Path, top_target_dir: Path | None = None) -> None:
    """Recreate target_dir's directory/file structure under dst_dir."""
    if top_target_dir is None:
        top_target_dir = target_dir

    for p in target_dir.iterdir():
        rel_path = p.relative_to(top_target_dir)
        dst_path = Path(dst_dir, str(rel_path))

        if p.is_dir():
            os.makedirs(dst_path, exist_ok=True)
            shadow_tree(dst_dir, p, top_target_dir)
        else:
            touch(dst_path)


def main() -> None:
    """Prompt for a target directory and build its shadow tree."""
    while True:
        ans = input("Enter destionation path: ")
        target_dir = Path(ans)
        if target_dir.exists() and target_dir.is_dir():
            break
        print("\nInvalid directory path, please try again")

    # The original dev script built the shadow tree next to the working
    # directory; keep that destination.
    shadow_tree_dst_dir = Path.cwd() / "shadowTree"
    os.makedirs(shadow_tree_dst_dir, exist_ok=True)

    shadow_tree(shadow_tree_dst_dir, target_dir)
    print("Done")


if __name__ == "__main__":
    main()
