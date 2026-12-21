# Introduction
Back up profiles from all kind of profiles. The location of these profiles somewhat resemble dotfiles on Linux but they are tend to be scattered at different locations, hence I wrote this app to tackle the chaos. Right now it's built on Windows only and targetting softwares on Windows.
# Roadmap
* Recipe TODO :
    * Allow for selecting files out of sync before deletion
    * Recipes:
        * WPS
        * Adobe series?
        * CAXA
        * OBS Studio
        * AutoHotkey

* ~~Recursive copy~~
* ~~Make it into an interactive CLI app~~
* ~~Store the software info into JSON file~~(It's non-goal, because you won't be able to set up a python function to maximize the versibility in that way)
* ~~Update/Sync mode~~
* Global balcklist
* Restore
* Move overrided file to trash before restoring
* Automatically adapt user name on different computer or operating system
* Linux support
* Edit file by condition or by platform
* dotfiles support
# Setbacks
* Registry backup isn't test on 32-bit Windows.
# How to use
## 1. Install dependencies and activate conda environment
```shell
conda env create -f environment.yml
conda activate profileBackup
```
## 2. Run the app in terminal
```shell
python -m profileBackup
```
## 3. Test and Debug
`--debug` runs the test suite with pytest:
```shell
python -m profileBackup --debug
```
## 4. Update dependencies
```shell
conda env update -f environment.yml
```
## 5. Configure your profiles
The `recipes/` folder is the user-editable configuration surface: add or edit recipe modules there to control which files and registry keys each profile backs up.
## 6. Behavior notes
- Real user directories under `C:/Users` are replaced with `Admin` in destination paths (e.g. `C:/Users/Hashub/...` becomes `C:/Users/Admin/...`), so backups stay portable across machines. Every occurrence is replaced. Set `BackupConfig.anonymize_username = None` to disable.
- The backup destination directory is never analysed or copied when a source tree contains it (it holds real backup output), and sources located inside the destination are excluded entirely. Application-data directories that merely happen to be named `Profiles` are still backed up.
- `--version`, `--help` and `--debug` have no side effects: recipes are only loaded and `log.yaml` is only created when an interactive backup starts.
