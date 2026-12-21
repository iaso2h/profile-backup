import os
from pathlib import Path

from profileBackup.backup import Profile, regQueryData
from recipes._autodesk import inventor_release_name

appDataPath = Path(os.getenv("APPDATA")).parent  # type: ignore

installPathStr, enabledChk = regQueryData(
    r"HKEY_LOCAL_MACHINE/SOFTWARE/Autodesk/Inventor/RegistryVersion[0-9.]+", "InstallLocation"
)


def getReleaseVersion(keyRelPath):
    return inventor_release_name(keyRelPath)


Profile(
    profileName="Inventor",
    enabled=True,
    categories=[
        {
            "type": "file",
            "categoryName": "Preferences",
            "enabled": True,
            "recursiveCopy": True,
            "silentReport": False,
            "parentSrcPaths": appDataPath.glob("Roaming/Autodesk/Inventor *"),
            "filterType": "include",
            "filterPattern": [
                "InventorCustomization.xml",
                "UserApplicationOptions.xml",
            ]
        },
        {
            "type": "registry",
            "categoryName": "Settings",
            "enabled": enabledChk,
            "recursiveCopy": True,
            "silentReport": False,
            "stripePathValue": True,
            "parentPaths": r"HKEY_CURRENT_USER/Software/Autodesk/Inventor/RegistryVersion[0-9.]+",
            "filterType": "include",
            "filterPattern": [
                ".*"
            ],
            "keyPathNamingConvention": getReleaseVersion,
        },
    ],
)
