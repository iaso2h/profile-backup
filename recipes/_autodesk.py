"""Shared Autodesk locale and release metadata for the AutoCAD and Inventor recipes."""

import re
from collections.abc import Iterable

AUTODESK_LOCALES: dict[str, str] = {
    "409": "ENU",
    "407": "DEU",
    "040C": "FRA",
    "410": "ITA",
    "040A": "ESP",
    "415": "PLK",
    "040E": "HUN",
    "405": "CSY",
    "419": "RUS",
    "416": "PTB",
    "804": "CHS",
    "404": "CHT",
    "412": "KOR",
    "411": "JPN",
}

# Ordered (releaseYear, internalRNumber) pairs; first match wins, so R15.0a -> 2002.
# The original table also carried a duplicate ("2000i", "R15.0a") entry that was unreachable.
AUTOCAD_RELEASES: tuple[tuple[int | str, str], ...] = (
    (2025, "R25.0"),
    (2024, "R24.3"),
    (2023, "R24.2"),
    (2022, "R24.1"),
    (2021, "R24.0"),
    (2020, "R23.1"),
    (2019, "R23.0"),
    (2018, "R22.0"),
    (2017, "R21.0"),
    (2016, "R20.1"),
    (2015, "R20.0"),
    (2014, "R19.1"),
    (2013, "R19.0"),
    (2012, "R18.2"),
    (2011, "R18.1"),
    (2010, "R18.0"),
    (2009, "R17.2"),
    (2008, "R17.1"),
    (2007, "R17.0"),
    (2006, "R16.2"),
    (2005, "R16.1"),
    (2004, "R16.0"),
    (2002, "R15.0a"),
    (2000, "R15.0"),
    ("R14", "R14.0"),
    ("R13", "R13.0"),
    ("R12", "R12.0"),
    ("R11", "R11.0"),
    ("R10", "R10.0"),
    ("R9", "R9.0"),
    ("R2.6", "R2.6"),
    ("R2.5", "R2.5"),
    ("R2.1", "R2.1"),
    ("R1.0", "R1.0"),
)

# Ordered (releaseYear, internalNumber) pairs in the same first-match order as the original table.
INVENTOR_RELEASES: tuple[tuple[int, str], ...] = (
    (2026, "30"),
    (2025, "29"),
    (2024, "28"),
    (2023, "27"),
    (2022, "26"),
    (2021, "25"),
    (2020, "24"),
    (2019, "23"),
    (2018, "22"),
    (2017, "21"),
    (2016, "20"),
    (2015, "19"),
    (2014, "18"),
    (2013, "17"),
    (2012, "16"),
    (2011, "15"),
    (2010, "14"),
    (2009, "13"),
    (2008, "12"),
    (2007, "11"),
    (2006, "10"),
    (2005, "9"),
    (2004, "8"),
    (2003, "7"),
    (2002, "6"),
    (2001, "5"),
    (2001, "4"),
    (2000, "3"),
    (2000, "2"),
    (1999, "1"),
)

_INVENTOR_VERSION_PAT = re.compile(r"RegistryVersion(\d+).?.*")


def internal_release_number_to_year(
    internal_release_number: str,
    releases: Iterable[tuple[int | str, str]] = AUTOCAD_RELEASES,
) -> str:
    """Return the release year for the first matching internal release number, else ''."""
    for release_year, release_number in releases:
        if release_number == internal_release_number:
            return str(release_year)
    return ""


def internal_language_code_to_name(locale_id: str) -> str:
    """Return the Autodesk language abbreviation for a locale id, else ''."""
    return AUTODESK_LOCALES.get(locale_id, "")


def autocad_release_name(key_rel_path: str) -> str:
    """Return the AutoCAD export name ('<year>_AutoCAD_<locale>') for a registry key path."""
    key_components = key_rel_path.split("\\")
    release_version = key_components[-1][key_components[-1].index(":") + 1 :]
    language = internal_language_code_to_name(release_version)
    language_name = f"AutoCAD_{language}" if language else ""
    return "{}_{}".format(
        internal_release_number_to_year(key_components[-2], AUTOCAD_RELEASES),
        language_name,
    )


def inventor_release_name(key_rel_path: str) -> str:
    """Return the Inventor export name for a registry key path (always 'Inventor')."""
    key_components = key_rel_path.split("\\")
    result = _INVENTOR_VERSION_PAT.match(key_components[-1])
    if not result:
        release_version = ""
    else:
        release_version = "_" + result.group(1)
    # Quirk preserved from the original recipe: release_version carries a leading "_"
    # while INVENTOR_RELEASES stores bare numbers, so the year lookup always misses
    # and the returned name is always "Inventor".
    return "Inventor{}".format(
        internal_release_number_to_year(release_version, INVENTOR_RELEASES),
    )

