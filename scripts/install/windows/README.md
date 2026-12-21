# AMD64_NT installer

The release workflow builds this Inno Setup installer after it builds and
installs the AMD64_NT source distribution. It packages the installed headless
CM3 system, source license notices, and a Microsoft signed x64 Visual C++
redistributable. The installer offers an optional download of Microsoft C++
Build Tools and the Windows SDK.

For a tag push, the build script checks that the source checkout is at the
release tag. A weekly dry run reads the release version from `scripts/version`.
The release job uses that checkout for Git metadata while compiling sources
from the distribution archive. The build script checks the installed
compiler's version, source commit, and AMD64_NT target. The output name and
version come from `scripts/version`, which must match a pushed tag.

## Build locally

Install the tagged AMD64_NT source distribution as described in
[`docs/INSTALL.md`](../../../docs/INSTALL.md). Install Inno Setup 7.1.1 and
Visual Studio with the C++ workload. Then run this from a PowerShell prompt:

```powershell
./scripts/install/windows/build-installer.ps1 `
  -Cm3Root 'C:\cm3' `
  -SourceRoot '.' `
  -NoticeRoot '.' `
  -ReleaseTag 'd5.12.4' `
  -OutputDir './installer-output' `
  -IsccPath 'C:\Program Files\Inno Setup 7\ISCC.exe'
```

Use the actual tag and paths for your build. `SourceRoot` must be a Git
checkout at the named tag. `NoticeRoot` can point at the extracted source
distribution when the checkout is sparse. The release workflow uses the
extracted `..\cm3` directory so package notices are included. Pass
`-VCRedistPath` if the build script cannot find the redistributable under
Visual Studio.

Keep the install prefix short on Windows. With a 42-character prefix,
building `m3-sys/cm3` on d5.12.4 generated a 1,067-character include
argument and failed at `M3ID.m3:58`, which has a 1,025-character buffer.

The script writes the installer and a SHA256 file to `OutputDir`. It verifies
the bundled redistributable's Microsoft signature before packaging. The
release workflow pins the Inno Setup download by SHA256 and checks its
publisher signature. It tests both install modes on a disposable Windows
runner. The smoke test checks fresh installation, upgrade cleanup, a second
upgrade from the release installer, refusal of an unowned CM3 directory,
protected all-users directory permissions, package notices, PATH order and
removal, and a small Modula-3 program built through the developer prompt.

Setup removes a previous installer-owned installation in the selected mode
before copying the new release. It refuses to copy into a nonempty directory
that it does not own. Uninstall leaves user files in the install directory.

An all-users installation protects its directory so standard accounts can
read and run CM3 but cannot change its files. An older all-users installation
without these protected permissions must be removed manually before upgrading.
Setup also requires an all-users install directory under parents that standard
accounts cannot replace. The default `C:\cm3` location meets that rule.
Setup refuses an existing directory unless it already has protected permissions.
Shipping packages with `cm3 -ship` into an all-users installation requires an
elevated prompt. Choose a per-user installation if you ship your own packages.

Setup removes files it installed, including local edits to `bin\cm3.cfg` or
`bin\config`, during an upgrade. Keep those changes outside the installation
or back them up first. If user packages remain after the previous uninstall,
Setup stops and reports their location. Move them out before running Setup
again.

The installer is unsigned unless the release team adds code signing. The
Build Tools option downloads Microsoft's current bootstrapper at install
time, verifies its signature, and installs the C++ workload with recommended
components, including the Windows SDK. The installer always checks the
bundled x64 Visual C++ runtime and installs it when needed.
