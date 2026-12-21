from pathlib import Path

from profileBackup.backup import Profile, regQueryData

rimeUserFolder, enabledChk = regQueryData(r"HKEY_CURRENT_USER/Software/Rime/Weasel", "RimeUserDir")

Profile(
    profileName="Rime",
    enabled=enabledChk,
    categories=[
        {
            "type": "file",
            "categoryName": "Profile",
            "enabled": True,
            "recursiveCopy": True,
            "silentReport": False,
            "parentSrcPaths": Path(rimeUserFolder),
            "filterType": "exclude",
            "filterPattern": [
                "build",
                "sync",
                "sounds",
                "*.userdb",
                "clipboard.json",
                "history.json",
                "file.json",
                "installation.yaml",
                "user.yaml",
                "weasel.yaml",
            ],
        },
    ]
)
