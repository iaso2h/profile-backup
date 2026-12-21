from pathlib import Path

from profileBackup.backup import Profile

Profile(
    profileName="Starship",
    enabled=True,
    categories=[
        {
            "type": "file",
            "categoryName": "Profile",
            "enabled": True,
            "recursiveCopy": True,
            "silentReport": False,
            "parentSrcPaths": Path.home(),
            "filterType": "include",
            "filterPattern": [
                "starship.toml",
            ]
        },
    ]
)
