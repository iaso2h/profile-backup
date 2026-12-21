import os
from pathlib import Path

from profileBackup.backup import Profile, regQueryData
from recipes._autodesk import autocad_release_name

appDataPath = Path(os.getenv('APPDATA')).parent  # type: ignore

installPathStr, enabledChk = regQueryData(
    r"HKEY_LOCAL_MACHINE/SOFTWARE/Autodesk/AutoCAD/R[0-9.]+/ACAD-[0-9]+:[0-9]+",
    "AcadLocation",
)


def getReleaseVersion(keyRelPath):
    return autocad_release_name(keyRelPath)


Profile(
    profileName="AutoCAD",
    enabled=True,
    categories=[
        {
            "type": "file",
            "categoryName": "Plot",
            "enabled": True,
            "recursiveCopy": True,
            "silentReport": False,
            "parentSrcPaths": appDataPath.glob("Roaming/Autodesk/AutoCAD*/*/*"),
            "filterType": "include",
            "filterPattern": lambda srcPath: srcPath.name.lower()
            not in [
                "acad.ctb",
                "acad.stb",
                "autodesk-color.stb",
                "autodesk-mono.stb",
                "dwf virtual pens.ctb",
                "fill patterns.ctb",
                "grayscale.ctb",
                "monochrome.ctb",
                "monochrome.stb",
                "screening 100%.ctb",
                "screening 25%.ctb",
                "screening 50%.ctb",
                "screening 75%.ctb",
            ]
            and (
                srcPath.name.lower()
                in [
                    "0___hq.pc3",
                    "acad.cuix",
                    "acadm.cuix",
                    "profile.aws",
                    "fixedprofile.aws",
                    "VLIDE.DSK",
                ]
                or srcPath.suffix == ".ctb"
                or srcPath.suffix == ".stb"
            ),
        },
        {
            "type": "file",
            "categoryName": "YSTool",
            "enabled": True,
            "recursiveCopy": True,
            "silentReport": False,
            "parentSrcPaths": "C:/ProgramData/IvySoft/YSTool/Freedom",
            "filterType": "include",
            "filterPattern": lambda _: True,
        },
        {
            "type": "file",
            "categoryName": "Tangent",
            "enabled": True,
            "recursiveCopy": True,
            "silentReport": False,
            "parentSrcPaths": "D:/Program Files/Tangent/TArchT20*",
            "filterType": "include",
            "filterPattern": [
                "SYS/*.lay",
                "SYS/tangent.cuix",
                "sys20x64/*.dwt",
                "sys24x64/*.dwt",
                "sys24x64/Tch.tmn",
            ],
        },
        {
            "type": "file",
            "categoryName": "Asset",
            "enabled": True,
            "recursiveCopy": True,
            "silentReport": False,
            "parentSrcPaths": "F:/Asset/AutoCAD",
            "filterType": "exclude",
            "filterPattern": [
                "AutoLispVault"
            ],
        },
        {
            "type": "registry",
            "categoryName": "Generic Settings",
            "enabled": enabledChk,
            "recursiveCopy": True,
            "silentReport": False,
            "stripePathValue": True,
            "parentPaths": r"HKEY_CURRENT_USER/Software/Autodesk/AutoCAD/R[0-9.]+/.+",
            "filterType": "exclude",
            "filterPattern": [
                r"\\LastLaunchedLanguage",
                r"\\3DGS Configuration$",
                r"\\CONSTRAINT$",
                r"\\Applications$",
                r"\\AssemblyMap$",
                r"\\AutodeskApps$",
                r"\\DwgConvert$",
                r"\\DwgConvert$",
                r"\\Loaded$",
                r"\\MiniDump$",
                r"\\Recent File List$",
                r"\\WebMobile$",
                r"\\*UILOCALE$",
                r"\\*LastTemplate$",
                r"\\*LogFilePath$",
            ],
            "keyPathNamingConvention": getReleaseVersion,
        },
    ],
)
