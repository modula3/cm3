param(
    [Parameter(Mandatory = $true)]
    [string] $VCRedistPath,
    [switch] $InstallBuildTools
)

$ErrorActionPreference = 'Stop'
$buildToolsUrl = 'https://aka.ms/vs/stable/vs_buildtools.exe'

if (-not (Test-Path -LiteralPath $VCRedistPath)) {
    throw 'The bundled Visual C++ runtime installer is missing.'
}

$requiredRuntimeVersion = [version] (Get-Item -LiteralPath $VCRedistPath).VersionInfo.ProductVersion

function Get-VCToolsPath {
    $vswhere = Join-Path ${env:ProgramFiles(x86)} 'Microsoft Visual Studio\Installer\vswhere.exe'
    if (-not (Test-Path -LiteralPath $vswhere)) {
        return $null
    }

    $installationPaths = @(& $vswhere -latest -products '*' -requires Microsoft.VisualStudio.Component.VC.Tools.x86.x64 -property installationPath)
    if ($LASTEXITCODE -ne 0) {
        return $null
    }

    foreach ($installationPath in $installationPaths) {
        $vcvars = Join-Path $installationPath 'VC\Auxiliary\Build\vcvars64.bat'
        if (Test-Path -LiteralPath $vcvars) {
            return $installationPath
        }
    }

    return $null
}

function Test-WindowsSdk {
    $kitsKey = 'HKLM:\SOFTWARE\Microsoft\Windows Kits\Installed Roots'
    if (-not (Test-Path -LiteralPath $kitsKey)) {
        return $false
    }

    $kitsRoot = (Get-ItemProperty -LiteralPath $kitsKey).KitsRoot10
    if (-not $kitsRoot) {
        return $false
    }

    $libraries = Join-Path $kitsRoot 'Lib'
    if (-not (Test-Path -LiteralPath $libraries)) {
        return $false
    }

    foreach ($sdkVersion in (Get-ChildItem -LiteralPath $libraries -Directory)) {
        $kernelLibrary = Join-Path $sdkVersion.FullName 'um\x64\kernel32.lib'
        $runtimeLibrary = Join-Path $sdkVersion.FullName 'ucrt\x64\ucrt.lib'
        if ((Test-Path -LiteralPath $kernelLibrary) -and
            (Test-Path -LiteralPath $runtimeLibrary)) {
            return $true
        }
    }

    return $false
}

function Test-VCRuntime {
    $runtimeKey = 'HKLM:\SOFTWARE\Microsoft\VisualStudio\14.0\VC\Runtimes\x64'
    if (-not (Test-Path -LiteralPath $runtimeKey)) {
        return $false
    }

    $runtime = Get-ItemProperty -LiteralPath $runtimeKey
    if ($runtime.Installed -ne 1) {
        return $false
    }

    try {
        return ([version] $runtime.Version.TrimStart('v')) -ge $requiredRuntimeVersion
    }
    catch {
        return $false
    }
}

try {
    if ($InstallBuildTools -and
        ((-not (Get-VCToolsPath)) -or (-not (Test-WindowsSdk)))) {
        Write-Output 'Downloading Microsoft Visual Studio Build Tools.'
        $bootstrapperPath = Join-Path ([System.IO.Path]::GetTempPath()) "cm3-vs-buildtools-$PID.exe"

        try {
            [Net.ServicePointManager]::SecurityProtocol = [Net.SecurityProtocolType]::Tls12
            Invoke-WebRequest -Uri $buildToolsUrl -OutFile $bootstrapperPath -UseBasicParsing

            $signature = Get-AuthenticodeSignature -LiteralPath $bootstrapperPath
            if ($signature.Status -ne 'Valid' -or
                $signature.SignerCertificate.Subject -notmatch 'O=Microsoft Corporation') {
                throw 'The downloaded Build Tools installer does not have a valid Microsoft signature.'
            }

            $arguments = @(
                '--add', 'Microsoft.VisualStudio.Workload.VCTools;includeRecommended',
                '--passive', '--norestart', '--wait'
            )

            Write-Output 'Installing the Microsoft C++ x64 toolchain and Windows SDK.'
            $installation = Start-Process -FilePath $bootstrapperPath -ArgumentList $arguments -Wait -PassThru
            if ($installation.ExitCode -eq 3010) {
                Write-Output 'Build Tools installation requires a restart.'
                exit 3010
            }
            if ($installation.ExitCode -ne 0) {
                throw "Build Tools installation failed with exit code $($installation.ExitCode)."
            }
            if (-not (Get-VCToolsPath)) {
                throw 'Build Tools setup finished, but the x64 C++ toolchain was not found.'
            }
            if (-not (Test-WindowsSdk)) {
                throw 'Build Tools setup finished, but the x64 Windows SDK was not found.'
            }
        }
        finally {
            Remove-Item -LiteralPath $bootstrapperPath -Force -ErrorAction SilentlyContinue
        }
    }

    if (-not (Test-VCRuntime)) {
        Write-Output 'Installing the Microsoft Visual C++ x64 runtime.'
        $installation = Start-Process -FilePath $VCRedistPath -ArgumentList @('/install', '/passive', '/norestart') -Wait -PassThru
        if ($installation.ExitCode -eq 3010) {
            Write-Output 'Visual C++ runtime installation requires a restart.'
            exit 3010
        }
        if ($installation.ExitCode -ne 0 -and -not (Test-VCRuntime)) {
            throw "Visual C++ runtime installation failed with exit code $($installation.ExitCode)."
        }
        if (-not (Test-VCRuntime)) {
            throw 'Visual C++ runtime setup finished, but the required x64 runtime was not found.'
        }
    }

    Write-Output 'CM3 prerequisites are ready.'
    exit 0
}
catch {
    Write-Error $_.Exception.Message
    exit 1
}
