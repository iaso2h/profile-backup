from pathlib import Path

from profileBackup.backup import Profile

Profile(
    profileName="demoBackup",
    enabled=False,
    categories=[
        {
            "type": "file",
            "categoryName": "Main",
            "enabled": False,
            "recursiveCopy": True,
            "silentReport": False,
            # 1. Path object
            # 2. Path glob generator (GeneratorType or map)
            # 3. string containing parent source directory (supports * and ** wildcards)
            # Demo source: the repo root (this recipe is disabled by default).
            "parentSrcPaths": Path(__file__).resolve().parent.parent,
            # 1. "exclude"
            # 2. "include"
            "filterType": "exclude",
            # 1. function with `srcPath` as parameter, return boolean
            # 2. list contains string(support */** wildcard character)
            "filterPattern": lambda srcPath: srcPath.is_dir()
                or str.startswith(srcPath.name, "Workspace"),
        },
    ]
)
