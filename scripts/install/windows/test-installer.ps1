param(
    [Parameter(Mandatory = $true)]
    [string] $InstallerPath,
    [Parameter(Mandatory = $true)]
    [string] $ReleaseTag,
    [Parameter(Mandatory = $true)]
    [string] $SourceCommit,
    [Parameter(Mandatory = $true)]
    [string] $IsccPath,
    [ValidateSet('CurrentUser', 'AllUsers')]
    [string] $InstallMode = 'CurrentUser',
    [string] $NoticeRoot,
    [string] $TestRoot,
    [switch] $IsolatedWindows,
    [switch] $SkipToolchainCheck
)

$ErrorActionPreference = 'Stop'
if ($InstallMode -eq 'AllUsers' -and $env:GITHUB_ACTIONS -ne 'true' -and -not $IsolatedWindows) {
    throw 'The all-users PATH test must run in a disposable Windows runner or VM.'
}
$uninstallKey = 'Software\Microsoft\Windows\CurrentVersion\Uninstall\CM3.AMD64_NT_is1'
if ((Test-Path -LiteralPath "Registry::HKEY_CURRENT_USER\$uninstallKey") -or
    (Test-Path -LiteralPath "Registry::HKEY_LOCAL_MACHINE\$uninstallKey")) {
    throw 'The test requires a Windows environment without an existing CM3 installer registration.'
}

$InstallerPath = (Resolve-Path -LiteralPath $InstallerPath).Path
$IsccPath = (Resolve-Path -LiteralPath $IsccPath).Path
if ($NoticeRoot) {
    $NoticeRoot = (Resolve-Path -LiteralPath $NoticeRoot).Path
}
if (-not $TestRoot) {
    $TestRoot = Join-Path ([System.IO.Path]::GetTempPath()) ('cm3-test-' + [guid]::NewGuid().ToString('N').Substring(0, 8))
}
$testRoot = [System.IO.Path]::GetFullPath($TestRoot)
if (Test-Path -LiteralPath $testRoot) {
    throw "The smoke test root already exists: $testRoot"
}
if ($InstallMode -eq 'AllUsers') {
    # The installer uses Windows PowerShell, which can create a directory with its ACL in one call.
    $windowsPowerShell = Join-Path $env:SystemRoot 'System32\WindowsPowerShell\v1.0\powershell.exe'
    & $windowsPowerShell -NoProfile -ExecutionPolicy Bypass -File `
        (Join-Path $PSScriptRoot 'install-directory-acl.ps1') `
        -Action Protect -Directory $testRoot
    if ($LASTEXITCODE -ne 0) {
        throw "Could not protect the all-users test root: $testRoot"
    }
} else {
    New-Item -ItemType Directory -Path $testRoot | Out-Null
}

if ($InstallMode -eq 'AllUsers') {
    $hive = [Microsoft.Win32.RegistryHive]::LocalMachine
    $environmentKeyName = 'SYSTEM\CurrentControlSet\Control\Session Manager\Environment'
    $modeArgument = ''
} else {
    $hive = [Microsoft.Win32.RegistryHive]::CurrentUser
    $environmentKeyName = 'Environment'
    $modeArgument = '/CURRENTUSER '
}
$registryRoot = [Microsoft.Win32.RegistryKey]::OpenBaseKey($hive, [Microsoft.Win32.RegistryView]::Registry64)
$environmentKey = $registryRoot.OpenSubKey($environmentKeyName, $true)
if (-not $environmentKey) {
    throw "Could not open the $InstallMode PATH registry key."
}
$hadOriginalPath = $environmentKey.GetValueNames() -contains 'Path'
if ($hadOriginalPath) {
    $originalPath = [string] $environmentKey.GetValue('Path', '', [Microsoft.Win32.RegistryValueOptions]::DoNotExpandEnvironmentNames)
    $originalPathKind = $environmentKey.GetValueKind('Path')
}

function Set-TestPath {
    param([string] $Value)
    $environmentKey.SetValue('Path', $Value, [Microsoft.Win32.RegistryValueKind]::ExpandString)
}

function Assert-TestPath {
    param([string] $Expected, [string] $Step)
    $actual = [string] $environmentKey.GetValue('Path', '', [Microsoft.Win32.RegistryValueOptions]::DoNotExpandEnvironmentNames)
    if ($actual -cne $Expected) {
        throw "$Step changed the $InstallMode PATH unexpectedly. Expected '$Expected', got '$actual'."
    }
}

function Assert-ProtectedDirectory {
    param([string] $InstallDir)
    if ($InstallMode -ne 'AllUsers') {
        return
    }

    $administrators = 'S-1-5-32-544'
    $system = 'S-1-5-18'
    $writeRights = [System.Security.AccessControl.FileSystemRights]::WriteData -bor
        [System.Security.AccessControl.FileSystemRights]::AppendData -bor
        [System.Security.AccessControl.FileSystemRights]::Delete -bor
        [System.Security.AccessControl.FileSystemRights]::DeleteSubdirectoriesAndFiles -bor
        [System.Security.AccessControl.FileSystemRights]::ChangePermissions -bor
        [System.Security.AccessControl.FileSystemRights]::TakeOwnership

    foreach ($path in @($InstallDir, (Join-Path $InstallDir 'bin'),
        (Join-Path $InstallDir 'unins000.exe'))) {
        $acl = Get-Acl -LiteralPath $path
        if ($path -eq $InstallDir -and
            (-not $acl.AreAccessRulesProtected -or
             $acl.GetOwner([System.Security.Principal.SecurityIdentifier]).Value -ne $administrators)) {
            throw "The all-users install directory has inherited permissions or an unsafe owner: $path"
        }
        foreach ($rule in $acl.GetAccessRules($true, $true,
            [System.Security.Principal.SecurityIdentifier])) {
            if ($rule.AccessControlType -eq [System.Security.AccessControl.AccessControlType]::Allow -and
                $rule.IdentityReference.Value -notin @($administrators, $system) -and
                ($rule.FileSystemRights -band $writeRights)) {
                throw "A standard account can write to the all-users installation: $path"
            }
        }
    }
}

function Invoke-Setup {
    param([string] $SetupPath, [string] $InstallDir, [string] $LogName, [switch] $CurrentUser)
    $logPath = Join-Path $testRoot $LogName
    $selectedMode = if ($CurrentUser) { '/CURRENTUSER ' } else { $modeArgument }
    $arguments = $selectedMode + '/VERYSILENT /SUPPRESSMSGBOXES /NORESTART /NOICONS ' +
        '/MERGETASKS="addpath,!buildtools" /DIR="' + $InstallDir + '" /LOG="' + $logPath + '"'
    $process = Start-Process -FilePath $SetupPath -ArgumentList $arguments -WindowStyle Hidden -Wait -PassThru
    return [pscustomobject]@{ ExitCode = $process.ExitCode; LogPath = $logPath }
}

function Invoke-Uninstall {
    param([string] $InstallDir, [string] $ExpectedPath)
    $uninstaller = Join-Path $InstallDir 'unins000.exe'
    if (-not (Test-Path -LiteralPath $uninstaller)) {
        throw "The installation has no uninstaller at $uninstaller."
    }
    $process = Start-Process -FilePath $uninstaller `
        -ArgumentList '/VERYSILENT /SUPPRESSMSGBOXES /NORESTART' `
        -WindowStyle Hidden -Wait -PassThru
    if ($process.ExitCode -ne 0) {
        throw "Uninstall failed with exit code $($process.ExitCode)."
    }
    if (Test-Path -LiteralPath (Join-Path $InstallDir 'bin\cm3.exe')) {
        throw 'Uninstall left the CM3 compiler in the test directory.'
    }
    Assert-TestPath -Expected $ExpectedPath -Step 'Uninstall'
}

function Assert-InstalledCm3 {
    param([string] $InstallDir)
    $compiler = Join-Path $InstallDir 'bin\cm3.exe'
    $launcher = Join-Path $InstallDir 'cm3-dev.bat'
    if (-not (Test-Path -LiteralPath $compiler) -or -not (Test-Path -LiteralPath $launcher)) {
        throw 'The installer did not install the compiler and developer prompt.'
    }
    $notice = Join-Path $InstallDir 'license\m3-libs\libm3\COPYRIGHT-CMASS'
    if (-not (Test-Path -LiteralPath $notice)) {
        throw "The installer did not include the libm3 package notice at $notice."
    }
    if ($NoticeRoot) {
        $sourceNotice = Join-Path $NoticeRoot 'm3-libs\libm3\COPYRIGHT-CMASS'
        $expectedHash = (Get-FileHash -LiteralPath $sourceNotice -Algorithm SHA256).Hash
        $actualHash = (Get-FileHash -LiteralPath $notice -Algorithm SHA256).Hash
        if ($actualHash -ne $expectedHash) {
            throw 'The installed libm3 notice does not match the source distribution.'
        }
    }
    Assert-ProtectedDirectory -InstallDir $InstallDir
    $version = & $compiler -version 2>&1 | Out-String
    if ($LASTEXITCODE -ne 0 -or
        $version -notmatch [regex]::Escape("version $ReleaseTag") -or
        $version -notmatch ('revision:\s+' + [regex]::Escape($SourceCommit)) -or
        $version -notmatch 'target:\s+AMD64_NT') {
        throw 'The installed compiler does not match the release tag and source commit.'
    }
    if (-not $SkipToolchainCheck) {
        & $launcher --check
        if ($LASTEXITCODE -ne 0) {
            throw 'The CM3 developer prompt could not initialize the x64 C++ environment.'
        }
    }
}

function Assert-CompilerBuild {
    param([string] $InstallDir)
    $projectRoot = Join-Path $testRoot 'project'
    $projectSource = Join-Path $projectRoot 'src'
    New-Item -ItemType Directory -Path $projectSource -Force | Out-Null
    @(
        'MODULE Main;'
        'IMPORT IO;'
        'BEGIN'
        '  IO.Put("CM3 installer test\n")'
        'END Main.'
    ) | Set-Content -LiteralPath (Join-Path $projectSource 'Main.m3') -Encoding ascii
    @(
        'import("libm3")'
        'implementation("Main")'
        'program("smoke")'
    ) | Set-Content -LiteralPath (Join-Path $projectSource 'm3makefile') -Encoding ascii
    $launcher = Join-Path $InstallDir 'cm3-dev.bat'
    $buildScript = Join-Path $projectRoot 'build.cmd'
    @(
        '@echo off'
        ('call "' + $launcher + '" --no-shell')
        'if errorlevel 1 exit /b 1'
        ('cd /d "' + $projectRoot + '"')
        'cm3 -build'
        'exit /b %errorlevel%'
    ) | Set-Content -LiteralPath $buildScript -Encoding ascii
    & $buildScript
    if ($LASTEXITCODE -ne 0) {
        throw 'The installed CM3 system could not build a small Modula-3 program.'
    }
    $program = Join-Path $projectRoot 'AMD64_NT\smoke.exe'
    $originalProcessPath = $env:PATH
    try {
        # Registry PATH updates do not change this PowerShell process.
        $env:PATH = (Join-Path $InstallDir 'bin') + ';' + $originalProcessPath
        $programOutput = (& $program 2>&1 | Out-String).Trim()
        $programExitCode = $LASTEXITCODE
    } finally {
        $env:PATH = $originalProcessPath
    }
    if ($programExitCode -ne 0 -or $programOutput -ne 'CM3 installer test') {
        throw "The test program exited with code $programExitCode and output '$programOutput'."
    }
}

try {
    $baseline = 'C:\cm3-path-baseline'
    $freshDir = Join-Path $testRoot 'fresh'
    $freshBin = Join-Path $freshDir 'bin'
    Set-TestPath -Value ''
    try {
        $setup = Invoke-Setup -SetupPath $InstallerPath -InstallDir $freshDir -LogName 'fresh.log'
        if ($setup.ExitCode -ne 0) {
            if (Test-Path -LiteralPath $setup.LogPath) {
                Get-Content -LiteralPath $setup.LogPath -Tail 80 |
                    ForEach-Object { Write-Output "Setup log: $_" }
            }
            throw "Fresh install failed with exit code $($setup.ExitCode). See $($setup.LogPath)."
        }
        Assert-TestPath -Expected $freshBin -Step 'Fresh install from an empty PATH'
        Assert-InstalledCm3 -InstallDir $freshDir
    } finally {
        if (Test-Path -LiteralPath (Join-Path $freshDir 'unins000.exe')) {
            Invoke-Uninstall -InstallDir $freshDir -ExpectedPath ''
        }
    }

    $manualDir = Join-Path $testRoot 'manual'
    $manualBin = Join-Path $manualDir 'bin'
    New-Item -ItemType Directory -Path $manualBin | Out-Null
    $manualCompiler = Join-Path $manualBin 'cm3.exe'
    'manual installation marker' | Set-Content -LiteralPath $manualCompiler -Encoding ascii
    Set-TestPath -Value $baseline
    $setup = Invoke-Setup -SetupPath $InstallerPath -InstallDir $manualDir -LogName 'manual.log'
    if ($setup.ExitCode -eq 0 -or
        -not (Test-Path -LiteralPath $manualCompiler) -or
        (Test-Path -LiteralPath (Join-Path $manualDir 'unins000.exe')) -or
        (Get-Content -LiteralPath $setup.LogPath -Raw) -notmatch 'does not own') {
        throw 'Setup did not refuse and preserve the unowned CM3 directory.'
    }
    Assert-TestPath -Expected $baseline -Step 'Refused manual installation'

    if ($InstallMode -eq 'AllUsers') {
        $existingDir = Join-Path $testRoot 'existing-empty'
        New-Item -ItemType Directory -Path $existingDir | Out-Null
        $originalExistingAcl = (Get-Acl -LiteralPath $existingDir).Sddl
        $setup = Invoke-Setup -SetupPath $InstallerPath -InstallDir $existingDir `
            -LogName 'existing-empty.log'
        $existingLog = Get-Content -LiteralPath $setup.LogPath -Raw
        if ($setup.ExitCode -eq 0 -or
            (Test-Path -LiteralPath (Join-Path $existingDir 'unins000.exe')) -or
            (Get-Acl -LiteralPath $existingDir).Sddl -cne $originalExistingAcl -or
            $existingLog -notmatch 'could not protect' -or
            $existingLog -notmatch [regex]::Escape($existingDir)) {
            throw 'Setup did not preserve an empty, unprotected directory.'
        }
        Assert-TestPath -Expected $baseline -Step 'Refused empty existing directory'

        $unsafeParent = Join-Path $testRoot 'unsafe-parent'
        New-Item -ItemType Directory -Path $unsafeParent | Out-Null
        $unsafeAcl = Get-Acl -LiteralPath $unsafeParent
        $users = [System.Security.Principal.SecurityIdentifier]::new('S-1-5-32-545')
        $inheritance = [System.Security.AccessControl.InheritanceFlags]'ContainerInherit, ObjectInherit'
        $unsafeRule = [System.Security.AccessControl.FileSystemAccessRule]::new(
            $users, [System.Security.AccessControl.FileSystemRights]::Modify,
            $inheritance, [System.Security.AccessControl.PropagationFlags]::None,
            [System.Security.AccessControl.AccessControlType]::Allow
        )
        $unsafeAcl.AddAccessRule($unsafeRule)
        Set-Acl -LiteralPath $unsafeParent -AclObject $unsafeAcl
        $unsafeDir = Join-Path $unsafeParent 'cm3'
        $setup = Invoke-Setup -SetupPath $InstallerPath -InstallDir $unsafeDir `
            -LogName 'unsafe-parent.log'
        if ($setup.ExitCode -eq 0 -or
            (Test-Path -LiteralPath (Join-Path $unsafeDir 'unins000.exe')) -or
            (Get-Content -LiteralPath $setup.LogPath -Raw) -notmatch 'could not protect') {
            throw 'Setup did not refuse an all-users directory under a writable parent.'
        }
        Assert-TestPath -Expected $baseline -Step 'Refused writable parent'
    }

    $fixturePayload = Join-Path $testRoot 'obsolete-package.txt'
    'obsolete installer file' | Set-Content -LiteralPath $fixturePayload -Encoding ascii
    $fixtureOutput = Join-Path $testRoot 'fixture-output'
    New-Item -ItemType Directory -Path $fixtureOutput | Out-Null
    & $IsccPath '--quiet' "-dFixtureFile=$fixturePayload" "-dOutputDir=$fixtureOutput" `
        (Join-Path $PSScriptRoot 'upgrade-fixture.iss')
    if ($LASTEXITCODE -ne 0) {
        throw 'Could not compile the prior-version installer fixture.'
    }
    $upgradeDir = Join-Path $testRoot 'upgrade'
    $upgradeBin = Join-Path $upgradeDir 'bin'
    $fixtureInstaller = Join-Path $fixtureOutput 'cm3-upgrade-fixture.exe'
    $fixture = Invoke-Setup -SetupPath $fixtureInstaller -InstallDir $upgradeDir -LogName 'fixture.log'
    if ($fixture.ExitCode -ne 0) {
        throw "Prior-version installer fixture failed with exit code $($fixture.ExitCode)."
    }
    $obsoletePackage = Join-Path $upgradeDir 'pkg\obsolete-package.txt'
    if (-not (Test-Path -LiteralPath $obsoletePackage)) {
        throw 'The prior-version installer did not create its obsolete package.'
    }
    $userData = Join-Path $upgradeDir 'user-data.txt'
    'keep this user data' | Set-Content -LiteralPath $userData -Encoding ascii
    Set-TestPath -Value $baseline
    if ($InstallMode -eq 'AllUsers') {
        $protectedKey = $registryRoot.OpenSubKey('Software\CM3\AMD64_NT', $true)
        if (-not $protectedKey) {
            throw 'The fixture did not create its protected directory record.'
        }
        try {
            $protectedKey.DeleteValue('ProtectedInstallDir')
            $refused = Invoke-Setup -SetupPath $InstallerPath -InstallDir $upgradeDir `
                -LogName 'unprotected-upgrade.log'
            if ($refused.ExitCode -eq 0 -or
                -not (Test-Path -LiteralPath $obsoletePackage) -or
                (Get-Content -LiteralPath $refused.LogPath -Raw) -notmatch 'no protected directory record') {
                throw 'Setup did not preserve an all-users installation without a protected directory record.'
            }
            Assert-TestPath -Expected $baseline -Step 'Refused unprotected upgrade'
        } finally {
            $protectedKey.SetValue('ProtectedInstallDir', $upgradeDir,
                [Microsoft.Win32.RegistryValueKind]::String)
            $protectedKey.Close()
        }

        $originalUpgradeAcl = Get-Acl -LiteralPath $upgradeDir
        $modifiedUpgradeAcl = Get-Acl -LiteralPath $upgradeDir
        $modifiedUpgradeAcl.AddAccessRule($unsafeRule)
        Set-Acl -LiteralPath $upgradeDir -AclObject $modifiedUpgradeAcl
        try {
            $refused = Invoke-Setup -SetupPath $InstallerPath -InstallDir $upgradeDir `
                -LogName 'modified-acl-upgrade.log'
            if ($refused.ExitCode -eq 0 -or
                -not (Test-Path -LiteralPath (Join-Path $upgradeDir 'unins000.exe')) -or
                -not (Test-Path -LiteralPath $obsoletePackage) -or
                (Get-Content -LiteralPath $refused.LogPath -Raw) -notmatch 'is not protected') {
                throw 'Setup did not preserve an installation with a modified ACL.'
            }
            Assert-TestPath -Expected $baseline -Step 'Refused modified ACL upgrade'
        } finally {
            Set-Acl -LiteralPath $upgradeDir -AclObject $originalUpgradeAcl
        }
    }
    try {
        $setup = Invoke-Setup -SetupPath $InstallerPath -InstallDir $upgradeDir -LogName 'upgrade.log'
        if ($setup.ExitCode -ne 0) {
            throw "Upgrade failed with exit code $($setup.ExitCode). See $($setup.LogPath)."
        }
        if ((Test-Path -LiteralPath $obsoletePackage) -or
            (Get-Content -LiteralPath $userData -Raw).Trim() -ne 'keep this user data') {
            throw 'Upgrade kept an obsolete package or removed user data.'
        }
        Assert-TestPath -Expected ($baseline + ';' + $upgradeBin) -Step 'Upgrade with an existing PATH'
        Assert-InstalledCm3 -InstallDir $upgradeDir
        if (-not $SkipToolchainCheck) {
            Assert-CompilerBuild -InstallDir $upgradeDir
        }
        $setup = Invoke-Setup -SetupPath $InstallerPath -InstallDir $upgradeDir `
            -LogName 'self-upgrade.log'
        if ($setup.ExitCode -ne 0) {
            throw "Upgrade from this installer failed with exit code $($setup.ExitCode). See $($setup.LogPath)."
        }
        Assert-TestPath -Expected ($baseline + ';' + $upgradeBin) -Step 'Upgrade from this installer'
        Assert-InstalledCm3 -InstallDir $upgradeDir
        if ((Get-Content -LiteralPath $userData -Raw).Trim() -ne 'keep this user data') {
            throw 'Upgrade from this installer removed user data.'
        }
    } finally {
        if (Test-Path -LiteralPath (Join-Path $upgradeDir 'unins000.exe')) {
            Invoke-Uninstall -InstallDir $upgradeDir -ExpectedPath $baseline
        }
        if ((Get-Content -LiteralPath $userData -Raw).Trim() -ne 'keep this user data') {
            throw 'Uninstall removed user data.'
        }
    }

    $leftoverDir = Join-Path $testRoot 'leftover-package'
    Set-TestPath -Value $baseline
    $fixture = Invoke-Setup -SetupPath $fixtureInstaller -InstallDir $leftoverDir `
        -LogName 'leftover-fixture.log'
    if ($fixture.ExitCode -ne 0) {
        throw 'The leftover-package installer fixture failed.'
    }
    $userPackage = Join-Path $leftoverDir 'pkg\user-package.txt'
    'user package' | Set-Content -LiteralPath $userPackage -Encoding ascii
    $setup = Invoke-Setup -SetupPath $InstallerPath -InstallDir $leftoverDir `
        -LogName 'leftover-upgrade.log'
    if ($setup.ExitCode -eq 0 -or
        -not (Test-Path -LiteralPath $userPackage) -or
        (Test-Path -LiteralPath (Join-Path $leftoverDir 'unins000.exe'))) {
        throw 'Setup did not stop after the old uninstall left a user package.'
    }
    $leftoverLog = Get-Content -LiteralPath $setup.LogPath -Raw
    if ($leftoverLog -notmatch 'previous CM3 installation was removed' -or
        $leftoverLog -notmatch [regex]::Escape($leftoverDir)) {
        throw 'The leftover-package message did not explain that the previous version was removed.'
    }
    Assert-TestPath -Expected $baseline -Step 'Refused upgrade with a leftover package'

    $preexistingDir = Join-Path $testRoot 'preexisting-path'
    $preexistingBin = Join-Path $preexistingDir 'bin'
    $preexistingPath = $baseline + ';' + $preexistingBin
    Set-TestPath -Value $preexistingPath
    try {
        $setup = Invoke-Setup -SetupPath $InstallerPath -InstallDir $preexistingDir -LogName 'preexisting-path.log'
        if ($setup.ExitCode -ne 0) {
            throw "Install with a preexisting PATH entry failed with exit code $($setup.ExitCode)."
        }
        Assert-TestPath -Expected $preexistingPath -Step 'Install with an existing CM3 entry'
        Assert-InstalledCm3 -InstallDir $preexistingDir
    } finally {
        if (Test-Path -LiteralPath (Join-Path $preexistingDir 'unins000.exe')) {
            Invoke-Uninstall -InstallDir $preexistingDir -ExpectedPath $preexistingPath
        }
    }

    if ($InstallMode -eq 'AllUsers') {
        $otherModeDir = Join-Path $testRoot 'other-mode'
        Set-TestPath -Value $baseline
        $fixture = Invoke-Setup -SetupPath $fixtureInstaller -InstallDir $otherModeDir `
            -LogName 'other-mode-fixture.log' -CurrentUser
        if ($fixture.ExitCode -ne 0) {
            throw 'The other-mode installer fixture failed.'
        }
        try {
            $setup = Invoke-Setup -SetupPath $InstallerPath -InstallDir $otherModeDir `
                -LogName 'other-mode-refusal.log'
            if ($setup.ExitCode -eq 0 -or
                -not (Test-Path -LiteralPath (Join-Path $otherModeDir 'pkg\obsolete-package.txt')) -or
                (Get-Content -LiteralPath $setup.LogPath -Raw) -notmatch 'other install mode') {
                throw 'Setup did not refuse a directory owned by the other install mode.'
            }
            Assert-TestPath -Expected $baseline -Step 'Refused other-mode installation'
        } finally {
            Invoke-Uninstall -InstallDir $otherModeDir -ExpectedPath $baseline
        }
    }

    Write-Output "Installer smoke check passed in $InstallMode mode for $ReleaseTag at $SourceCommit."
} finally {
    if ($hadOriginalPath) {
        $environmentKey.SetValue('Path', $originalPath, $originalPathKind)
    } else {
        $environmentKey.DeleteValue('Path', $false)
    }
    $environmentKey.Close()
    $registryRoot.Close()
}
