"""Command-line entry point for the profile backup tool."""

import argparse
import sys

from . import __version__


def parse_args() -> argparse.Namespace:
    """Parse command-line arguments for the profile backup utility."""
    parser = argparse.ArgumentParser(
        description="Backup software profiles on Windows",
        epilog="Run without arguments to start in interactive mode.",
        formatter_class=argparse.RawDescriptionHelpFormatter,
        add_help=True,
    )

    parser.add_argument(
        "-d", "--debug",
        action="store_true",
        help="Run tests in debug mode and enable verbose logging",
    )

    parser.add_argument(
        "-v", "--version",
        action="version",
        version=f"%(prog)s {__version__}",
    )

    return parser.parse_args()


def main() -> int:
    """Main entry point; returns the process exit code."""
    args = parse_args()

    if args.debug:
        import pytest
        return pytest.main(["-vv"])

    # Everything below runs only for an interactive backup: importing the CLI or
    # the recipes must not happen for --version/--help/--debug.
    from .recipe_loader import load_recipes
    from .session import BackupSession

    session = BackupSession()
    session.output.log_path = session.resolve_log_path()
    book = load_recipes(output=session.output)

    from . import cli

    cli.program(session, book)
    return 0


if __name__ == "__main__":
    sys.exit(main())
