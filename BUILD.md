# ASuite building instructions

## Lazarus version
Lazarus 2.0.10 and FPC 3.2 are required for building ASuite. Older Lazarus & FPC versions aren't tested. 

## Sources
You must get sources from git repository (and submodule AsuiteComps) hosted in github.

```
$ git clone https://github.com/salvadorbs/Asuite.git
$ cd Asuite
$ git submodule init
$ git submodule update
```

For more informations, see https://docs.github.com/en/free-pro-team@latest/github/creating-cloning-and-archiving-repositories/cloning-a-repository and https://github.com/git-guides/git-clone

## Third party components
Once Lazarus is installed, you need to install these components from OPM (Online Package Manager):
- Lazarus VirtualTree https://github.com/blikblum/VirtualTreeView-Lazarus
- mORMot 1.18 http://synopse.info/fossil/wiki?name=SQLite3+Framework (probably you need download http://synopse.info/files/sqlite3fpc.7z and extract files in subfolder onlinepackagemanager\packages\mormot\static)
- BGRA Controls https://github.com/bgrabitmap/bgracontrols
- JPPack https://github.com/jackdp/JPPack
- HashLib4Pascal https://github.com/Xor-el/HashLib4Pascal
- Unique Instance https://github.com/blikblum/luipack/tree/master/uniqueinstance
- KControls https://github.com/kryslt/KControls

You need a last component, ASuiteComps, who you will find in subfolder https://github.com/salvadorbs/Asuite/tree/develop/3p/ASuiteComps. Install it and rebuild the IDE.

## Linux packages

The release workflow builds `.deb`, `.rpm` and `.AppImage` packages for the
Qt6 widgetset. GTK2, GTK3 and Qt5 are compiled in CI but are not distributed.
The Qt6 packages can be built locally:

```bash
# Build a clean release binary
lazbuild ASuite.lpi --no-write-project --build-mode=Release_GH_Action --widgetset=qt6

# Create the release package formats in dist/
utils/build-linux-packages.sh --version 2.1.0 --widgetset qt6
```

Use `--formats deb,rpm,appimage,zip,tar.gz` to select the formats (the script
also supports GTK2/GTK3/Qt5 and portable archives for local builds) and
`--output DIR` to choose another output directory. The script requires:

- `nfpm` for `.deb` and `.rpm` (https://github.com/goreleaser/nfpm)
- `linuxdeploy` (recommended) or `appimagetool` for `.AppImage`
- `patchelf` for portable Qt archives, so the bundled `libQt5Pas`/`libQt6Pas`
  can be found through an `$ORIGIN` rpath
- `zip` for portable zip archives (local builds)
- `dpkg-deb`, `rpm`, `desktop-file-validate` and `appstreamcli` to validate the
  generated packages (the CI installs them automatically)

The release package is `asuite-qt6`; the script can also build `asuite` (GTK3)
and `asuite-qt5` locally. They conflict with each other because they install
the same desktop entry and resources; the AppImage and portable archives can
be used side by side. The Qt portable archives bundle the Lazarus Qt bindings
but still use the Qt runtime provided by the system.

The CI action in `.github/actions/linux-packages` also installs every generated
package in a clean container (Ubuntu 24.04 for `.deb`, Fedora for `.rpm`),
checks that the executable has no missing shared libraries and starts the GUI
under Xvfb. It verifies the package layout (expected files present, no build or
runtime artifacts, package name and version matching the build) and validates
the desktop entry, its `Icon=`/`Exec=` targets and the AppStream metadata on
the installed packages and inside the AppImage. The AppImage is smoke-tested in
the same way. Release assets are flattened into `release/` and published
together with a `SHA256SUMS` file; the third-party packaging tools are pinned
by version and verified by SHA-256.

Each build job uploads its binary in `ASuite - <job> (build)`. Each package is
uploaded as its own artifact directly by the job that builds it:

- `ASuite - deb Qt6`: Qt6 `.deb`
- `ASuite - rpm Qt6`: Qt6 `.rpm`
- `ASuite - AppImage Qt6`: Qt6 `.AppImage`
- `ASuite - Windows zip`: Windows portable `.zip`
- `ASuite - Windows setup`: Windows installer

GTK2, GTK3 and Qt5 only upload their build artifact. The publish job downloads
all package artifacts and verifies that the release contains exactly one
`.deb`, one `.rpm`, one `.AppImage`, one `.zip` and one `setup.exe` before
creating `SHA256SUMS` and publishing the assets.

## Windows packages

The release workflow builds a portable zip archive and an Inno Setup installer
from the win64 build. The installer is described by `utils/setup.iss`; the
version is passed by the pipeline so it always matches the release tag:

```powershell
ISCC.exe /DMyAppVersion=2.1.0 utils\setup.iss
```

Both packages contain `ASuite.exe`, `docs`, `locale` and `themes`; build
artifacts such as `ASuite.dbg`, `ASuite.mab` and local settings are left out.
The CI installs the generated installer silently into a temporary directory,
checks the shipped files and runs the uninstaller again, so a broken
`setup.iss` fails the build before anything is published.


## Help?
Open an issue, if you can't find a component or you can't build correctly the project.
