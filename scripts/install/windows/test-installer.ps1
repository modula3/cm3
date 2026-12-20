param(
    [Parameter(Mandatory = $true)]
    [string] $InstallerPath,
    [Parameter(Mandatory = $true)]
    [string] $ReleaseTag,
    [Parameter(Mandatory = $true)]
    [string] $SourceCommit,
    [string] $TestRoot
)

$ErrorActionPreference = 'Stop'
$InstallerPath = (Resolve-Path -LiteralPath $InstallerPath).Path
if (-not $TestRoot) {
    $TestRoot = Join-Path ([System.IO.Path]::GetTempPath()) ('cm3-test-' + [guid]::NewGuid().ToString('N').Substring(0, 8))
}
$testRoot = [System.IO.Path]::GetFullPath($TestRoot)
if (Test-Path -LiteralPath $testRoot) {
    throw "The smoke test installation path already exists: $testRoot"
}
$projectRoot = Join-Path (Split-Path -Parent $testRoot) ('cm3-project-' + [guid]::NewGuid().ToString('N').Substring(0, 8))
$setupLog = Join-Path ([System.IO.Path]::GetTempPath()) ('cm3-setup-' + [guid]::NewGuid().ToString('N') + '.log')
$pathBefore = [string] (Get-ItemProperty -Path 'HKCU:\Environment' -Name Path -ErrorAction SilentlyContinue).Path
$setupArguments = '/CURRENTUSER /VERYSILENT /SUPPRESSMSGBOXES /NORESTART /NOICONS ' +
    '/MERGETASKS="addpath,!buildtools" /DIR="' + $testRoot + '" /LOG="' + $setupLog + '"'

try {
    $setup = Start-Process -FilePath $InstallerPath -ArgumentList $setupArguments -Wait -PassThru
    if ($setup.ExitCode -ne 0) {
        throw "Installer failed with exit code $($setup.ExitCode). See $setupLog."
    }

    $compiler = Join-Path $testRoot 'bin\cm3.exe'
    $launcher = Join-Path $testRoot 'cm3-dev.bat'
    if (-not (Test-Path -LiteralPath $compiler) -or
        -not (Test-Path -LiteralPath $launcher)) {
        throw 'The installer did not install the compiler and developer prompt.'
    }

    $pathAfterSetup = [string] (Get-ItemProperty -Path 'HKCU:\Environment' -Name Path -ErrorAction SilentlyContinue).Path
    if ($pathAfterSetup.Split(';') -notcontains (Join-Path $testRoot 'bin')) {
        throw 'The installer did not add its bin directory to the user PATH.'
    }

    $version = & $compiler -version 2>&1 | Out-String
    if ($LASTEXITCODE -ne 0 -or
        $version -notmatch [regex]::Escape("version $ReleaseTag") -or
        $version -notmatch ('revision:\s+' + [regex]::Escape($SourceCommit)) -or
        $version -notmatch 'target:\s+AMD64_NT') {
        throw 'The installed compiler does not match the release tag and source commit.'
    }

    & $launcher --check
    if ($LASTEXITCODE -ne 0) {
        throw 'The CM3 developer prompt could not initialize the x64 C++ environment.'
    }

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
    $programOutput = (& $program 2>&1 | Out-String).Trim()
    if ($LASTEXITCODE -ne 0 -or $programOutput -ne 'CM3 installer test') {
        throw 'The test program did not run with the expected output.'
    }

    Write-Output "Installer smoke check passed for $ReleaseTag at $SourceCommit."
}
finally {
    $uninstaller = Join-Path $testRoot 'unins000.exe'
    if (Test-Path -LiteralPath $uninstaller) {
        $uninstall = Start-Process -FilePath $uninstaller -ArgumentList '/VERYSILENT /SUPPRESSMSGBOXES /NORESTART' -Wait -PassThru
        if ($uninstall.ExitCode -ne 0) {
            throw "Uninstall failed with exit code $($uninstall.ExitCode)."
        }
        if (Test-Path -LiteralPath (Join-Path $testRoot 'bin\cm3.exe')) {
            throw 'Uninstall left the CM3 compiler in the test directory.'
        }
        $pathAfterUninstall = [string] (Get-ItemProperty -Path 'HKCU:\Environment' -Name Path -ErrorAction SilentlyContinue).Path
        if ($pathAfterUninstall -ne $pathBefore) {
            throw 'Uninstall did not restore the user PATH.'
        }
    }
}
