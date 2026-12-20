# AMD64_NT installer

The release workflow builds this Inno Setup installer after it builds and
installs the AMD64_NT source distribution. It packages the installed headless
CM3 system, source license notices, and a Microsoft signed x64 Visual C++
redistributable. The installer offers an optional download of Microsoft C++
Build Tools and the Windows SDK.

The build script checks that the source checkout is at the release tag. The
release job uses that checkout for Git metadata while compiling sources from
the distribution archive. This keeps the compiler's GitInfo at the tag. The
build script checks the installed compiler's tag, source commit, and AMD64_NT
target. The output name and version come from the tag.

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
distribution when the checkout is sparse. Pass `-VCRedistPath` if the build
script cannot find the redistributable under Visual Studio.

Keep the extraction, build, and install paths short on Windows. A long build
path can exceed the compiler's generated include path limit in d5.12.4.

The script writes the installer and a SHA256 file to `OutputDir`. It verifies
the bundled redistributable's Microsoft signature before packaging. The
release workflow pins the Inno Setup download by SHA256 and checks its
publisher signature. It then installs and uninstalls the generated installer
in a temporary user location, checks PATH cleanup, and compiles and runs a
small Modula-3 program through the developer prompt.

The installer is unsigned unless the release team adds code signing. The
Build Tools option downloads Microsoft's current bootstrapper at install
time, verifies its signature, and installs the C++ workload with recommended
components, including the Windows SDK. The installer always checks the
bundled x64 Visual C++ runtime and installs it when needed.
