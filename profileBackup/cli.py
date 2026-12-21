"""Interactive command-line flow for the profile backup tool."""

from __future__ import annotations

import os
from collections.abc import Callable
from pathlib import Path
from typing import Any

import beaupy
import psutil

from .output import console_line_count, human_readable_size
from .profile import RecipeBook
from .session import BackupSession


def find_removable_drives() -> tuple[list[str], list[str]]:
    """Return rich-labeled and raw mountpoints of removable drives."""
    removable_drive_raw = [
        partition.mountpoint
        for partition in psutil.disk_partitions()
        if "removable" in partition.opts
    ]
    removable_drive_rich = ["[blue]" + mountpoint for mountpoint in removable_drive_raw]
    return removable_drive_rich, removable_drive_raw


def ntfs_drive_letters() -> list[str]:
    """Return one-letter drive identifiers of NTFS-formatted partitions."""
    partitions = psutil.disk_partitions()
    return [partition.device[:1] for partition in partitions if partition.fstype == "NTFS"]


def keyboard_interrupt_exit(session: BackupSession) -> None:
    """Report a user interrupt and exit with status code 1."""
    session.output.report("[red]Interrupt by user[/red]")
    raise SystemExit(1)


def abort_exit(session: BackupSession) -> None:
    """Report a user abort and exit with status code 1."""
    session.output.report("[red]Abort by user[/red]")
    raise SystemExit(1)


def _prompt(session: BackupSession, func: Callable[..., Any], *args: Any, **kwargs: Any) -> Any:
    """Call an interactive beaupy function, turning interrupts and aborts into exits."""
    try:
        return func(*args, **kwargs)
    except KeyboardInterrupt:
        keyboard_interrupt_exit(session)
    except beaupy.Abort:
        abort_exit(session)


def _reset_profile_counts(book: RecipeBook) -> None:
    """Zero backup_count and backup_size on every enabled profile in book."""
    for profile in book.profiles:
        if profile.enabled:
            profile.backup_count = 0
            profile.backup_size = 0


def delete_obsolete_dst_files(session: BackupSession) -> None:
    """Preview and optionally delete destination files that are absent from sources."""
    sync_file_to_delete_chk = False
    for profile_name, sync_files_to_delete_by_parent in session.sync_files_to_delete.items():
        for parent_path, file_to_delete in sync_files_to_delete_by_parent.items():
            if file_to_delete:
                if not sync_file_to_delete_chk:
                    sync_file_to_delete_chk = True
                    session.output.report(
                        f"\n{session.output.timestamp()}[red bold]Files listed below doesn't exist in source paths.[/red bold]"
                    )

                session.output.report(
                    f"[white]{session.output.timestamp()}[green bold]{profile_name}[/green bold] [yellow]{parent_path}:[/yellow][/white]"
                )
                for f in file_to_delete:
                    file_size = human_readable_size(f.stat().st_size)
                    session.output.report(f"  [red]{f}[/red][blue]({file_size})[/blue]")

    if not sync_file_to_delete_chk:
        return

    ans = _prompt(
        session,
        beaupy.confirm,
        "[white]The files in destination listed above aren't found in the source paths. Do you want to delete them?[/white]",
        yes_text="[blue]Yes[/blue]",
        no_text="[blue]No[/blue]",
        default_is_yes=False,
    )
    if not ans:
        return

    delete_count_total = 0
    delete_size_total = 0
    delete_count_by_profile = 0
    delete_size_by_profile = 0
    session.output.report("\n\n\n\n\n")
    session.output.export_log = True

    for profile_name, sync_files_to_delete_by_parent in session.sync_files_to_delete.items():
        if not any(list(sync_files_to_delete_by_parent.values())):
            continue

        session.output.report(f"  [red]Deleting files/dirs from Profile {profile_name}[/red]")
        delete_count_by_profile = 0
        delete_size_by_profile = 0
        for parent_path, file_to_delete in sync_files_to_delete_by_parent.items():
            session.output.report(
                f"    [red]Deleting files/dirs from Profile {profile_name} [yellow]{parent_path}[/yellow][/red]"
            )
            delete_count_by_parent_dst = 0
            delete_size_by_parent_dst = 0
            if file_to_delete:
                for f in file_to_delete:
                    delete_count_by_parent_dst += 1
                    if f.is_dir():
                        os.rmdir(f)
                    else:
                        delete_size_by_parent_dst += f.stat().st_size
                        os.remove(f)

                delete_size_by_profile += delete_size_by_parent_dst
                delete_count_by_profile += delete_count_by_parent_dst
                session.output.report(
                    f"    [red][purple]{delete_count_by_parent_dst}[/purple] files/dirs of [blue]{human_readable_size(delete_size_by_parent_dst)}[/blue] deleted from: [yellow]{parent_path}[/yellow][/red]"
                )

        delete_count_total += delete_count_by_profile
        delete_size_total += delete_size_by_profile
        session.output.report(
            f"  [red][purple]{delete_count_by_profile}[/purple] files/dirs of [blue]{human_readable_size(delete_size_by_profile)}[/blue] deleted from Profile: {profile_name}[/red]"
        )

    session.output.report(
        f"[bold red][purple bold]{delete_count_total}[/purple bold] obsolete files/directories of [blue bold]{human_readable_size(delete_size_total)}[/blue bold] have been removed[/bold red]"
    )

    session.output.export_log = False


def parse_backup_files(
    session: BackupSession,
    chosen_profile_names: list[str],
    book: RecipeBook,
) -> None:
    """Back up chosen profiles and report per-profile and total summaries."""
    if not session.config.dry_run:
        os.makedirs(str(session.config.dest_path), exist_ok=True)

    session.output.export_log = True
    profiles = {profile.profile_name: profile for profile in book.profiles}

    profile_names_valid = []
    for profile_name in chosen_profile_names:
        profile = profiles[profile_name]
        if not profile.enabled:
            continue

        buffer_output: list[str] = []
        buffer_output.append(
            f"\n{session.output.timestamp()}[white]Checking up [green bold]{profile.profile_name}[/green bold][/white]..."
        )
        for category in profile.categories:
            if not category.enabled:
                continue
            buffer_output = category.backup(session, buffer_output)
            profile.backup_count += category.backup_count
            profile.backup_size += category.backup_size

        if profile.backup_count > 0:
            buffer_output.append(
                "\n{}[white]{} [purple bold]{}[/purple bold] files/registry sets of [blue bold]{}[/blue bold] for [green bold]{}[/green bold].[/white]".format(
                    session.output.timestamp(),
                    session.found_message,
                    profile.backup_count,
                    human_readable_size(profile.backup_size),
                    profile.profile_name,
                )
            )

            profile_names_valid.append(profile_name)
        else:
            buffer_output.append(
                "\n{}[white]Skipped [purple bold]{}[/purple bold] files/registry sets of [blue bold]{}[/blue bold] for [green bold]{}[/green bold].[/white]".format(
                    session.output.timestamp(),
                    profile.backup_count,
                    human_readable_size(profile.backup_size),
                    profile.profile_name,
                )
            )
            buffer_output.append(
                f"\n{session.output.timestamp()}[white]Skipped [purple bold]{profile.backup_count}[/purple bold] files/registry sets of [blue bold]{human_readable_size(profile.backup_size)}[/blue bold] for [green bold]{profile.profile_name}[/green bold].[/white]"
            )
            buffer_output[0] = buffer_output[0].replace("Checking up", "Skipped")

        for line in buffer_output:
            session.output.report(line)

    session.output.report(
        "\n{}[white]{} [purple bold]{}[/purple bold] files of [blue bold]{}[/blue bold] for [green bold]{}[/green bold] out of [purple bold]{}[/purple bold] chosen profiles.[/white]\n\n\n\n\n".format(
            session.output.timestamp(),
            session.found_message,
            session.total_backup_count,
            human_readable_size(session.total_file_backup_size),
            profile_names_valid,
            len(chosen_profile_names),
        )
    )

    session.output.export_log = False


def end_dry_run_prompt(session: BackupSession, book: RecipeBook, chosen: list[str]) -> None:
    """Ask whether to end dry-run mode and rerun the backup for real if confirmed."""
    session.config.dry_run = not _prompt(
        session,
        beaupy.confirm,
        "End the [purple bold]dry run mode[/purple bold] and confirm the whole backup process?",
        yes_text="[blue]Yes[/blue]",
        no_text="[blue]No[/blue]",
        default_is_yes=True,
    )

    if not session.config.dry_run:
        _reset_profile_counts(book)
        session.reset_results()
        parse_backup_files(session, chosen, book)


def run_interactive_backup(session: BackupSession, book: RecipeBook, chosen: list[str]) -> None:
    """Run the backup and post-processing steps after the backup options are chosen."""
    parse_backup_files(session, chosen, book)

    if session.config.dry_run:
        if session.total_backup_count > 0:
            end_dry_run_prompt(session, book, chosen)

        delete_obsolete_dst_files(session)
    else:
        delete_obsolete_dst_files(session)
        session.output.report(
            "\n[purple bold]Everything is already up-to-date! You're good to go.[/purple bold]"
        )


def _choose_copy_mode(session: BackupSession) -> None:
    """Prompt for sync/update copy mode and store it in session.config.copy_sync."""
    session.output.report("[white]Select copy mode[/white]")

    copy_mode = ["Sync", "Update"]
    ans = _prompt(session, beaupy.select, copy_mode, return_index=True)
    session.config.copy_sync = True if ans == 0 else False


def _choose_profiles(session: BackupSession, book: RecipeBook) -> list[str]:
    """Prompt for the profiles to back up and return their names."""
    session.output.report("[white]Select profile to back up:[/white]")
    profile_name_poll = book.enabled_names()
    return _prompt(
        session,
        beaupy.select_multiple,
        profile_name_poll,
        tick_character="■",
        ticked_indices=list(range(len(profile_name_poll))),
        minimal_count=1,
        pagination=True,
        page_size=console_line_count(),
    )


def _choose_destination(session: BackupSession) -> Path:
    """Prompt for the destination root and return it with a trailing Profiles folder."""
    dst_paths_rich, dst_paths_raw = find_removable_drives()
    dst_paths_rich.append(
        f"[blue]Current Working Directory([yellow]{session.config.cwd}\\\\[/yellow])[/blue]"
    )
    dst_paths_rich.append("[blue]Custom Path[/blue]")
    all_drives = ntfs_drive_letters()
    cwd_index = len(dst_paths_rich) - 2
    custom_index = len(dst_paths_rich) - 1
    session.output.report("[white]Choose the path to store the files:[/white]")
    ans = _prompt(session, beaupy.select, dst_paths_rich, return_index=True)

    if ans == cwd_index:
        dest_path = Path(session.config.cwd, "Profiles")
    elif ans == custom_index:
        while True:
            dst = Path(
                _prompt(
                    session,
                    beaupy.prompt,
                    "Input the parent folder path you want store your profiles in:",
                )
            )
            if not dst.exists():
                anchor_path = Path(dst.anchor)

                if (
                    not anchor_path.exists()
                    or str(anchor_path)[-1:] != "\\"
                    or str(anchor_path).upper() not in all_drives
                ):
                    session.output.report("[red]Invalid path. Please try again.[/red]")
                else:
                    ans = _prompt(
                        session,
                        beaupy.confirm,
                        f"Folder [yellow]{str(dst)}[/yellow] doesn't exist, do you want to create one?",
                        default_is_yes=True,
                        yes_text="[blue]Yes[/blue]",
                        no_text="[blue]No[/blue]",
                    )
                    if ans:
                        dest_path = Path(dst, "Profiles")
                        break
                    else:
                        abort_exit(session)
            else:
                dest_path = Path(dst, "Profiles")
                break
    else:
        dest_path = Path(str(dst_paths_raw[ans]), "Profiles")

    session.config.dest_path = dest_path
    return dest_path


def _confirm_dry_run(session: BackupSession, destination: Path) -> None:
    """Prompt whether to preview the backup in dry-run mode and store the answer."""
    session.config.dry_run = _prompt(
        session,
        beaupy.confirm,
        f"Backing up file in [yellow]{destination}[/yellow]. Do you want to run in [purple bold]dry run mode[/purple bold] first?",
        yes_text="[blue]Yes. I just want to preview the result.[/blue]",
        no_text="[blue]No. Back up my files right away.[/blue]",
        default_is_yes=True,
    )


def program(session: BackupSession, book: RecipeBook) -> None:
    """Run the full interactive backup flow."""
    beaupy.Config.raise_on_interrupt = True
    beaupy.Config.raise_on_escape = True

    _choose_copy_mode(session)
    chosen = _choose_profiles(session, book)
    destination = _choose_destination(session)
    session.config.dest_path = destination
    _confirm_dry_run(session, destination)
    run_interactive_backup(session, book, chosen)
