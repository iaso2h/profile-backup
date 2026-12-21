from pathlib import Path

from profileBackup.backup import Profile, regQueryData

installPathStr, enabledChk = regQueryData(r"HKEY_CURRENT_USER/Software/Vivaldi", "DestinationFolder")

Profile(
    profileName="Vivaldi",
    enabled=enabledChk,
    categories=[
        {
            "type": "file",
            "categoryName": "Profile",
            "enabled": enabledChk,
            "recursiveCopy": True,
            "silentReport": False,
            "parentSrcPaths": Path(installPathStr, "User Data/Default"),
            "filterType": "include",
            "filterPattern": [
                "Preferences",
                "Shortcuts",
            ]
        },
    ]
)
