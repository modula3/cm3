param(
    [Parameter(Mandatory = $true)]
    [string] $Cm3Root,
    [Parameter(Mandatory = $true)]
    [string] $SourceRoot,
    [Parameter(Mandatory = $true)]
    [string] $ReleaseTag,
    [Parameter(Mandatory = $true)]
    [string] $OutputDir,
    [Parameter(Mandatory = $true)]
    [string] $IsccPath,
    [string] $NoticeRoot = $SourceRoot,
    [string] $VCRedistPath,
    [switch] $AllowUntaggedSource
)

$ErrorActionPreference = 'Stop'

if ($ReleaseTag -notmatch '^d(\d+\.\d+\.\d+)$') {
    throw "Expected a release tag such as d5.12.4, got '$ReleaseTag'."
}
$appVersion = $Matches[1]

$Cm3Root = (Resolve-Path -LiteralPath $Cm3Root).Path
$SourceRoot = (Resolve-Path -LiteralPath $SourceRoot).Path
$NoticeRoot = (Resolve-Path -LiteralPath $NoticeRoot).Path
$IsccPath = (Resolve-Path -LiteralPath $IsccPath).Path
$OutputDir = [System.IO.Path]::GetFullPath($OutputDir)
$scriptRoot = Split-Path -Parent $PSCommandPath

$compiler = Join-Path $Cm3Root 'bin\cm3.exe'
$configuration = Join-Path $Cm3Root 'bin\cm3.cfg'
if (-not (Test-Path -LiteralPath $compiler) -or
    -not (Test-Path -LiteralPath $configuration)) {
    throw 'The CM3 installation needs bin\cm3.exe and bin\cm3.cfg.'
}

$sourceCommit = (& git -C $SourceRoot rev-parse HEAD).Trim()
if ($LASTEXITCODE -ne 0) {
    throw 'Could not read the source revision.'
}
$versionFile = Join-Path $SourceRoot 'scripts\version'
$versionLines = @(Get-Content -LiteralPath $versionFile | Where-Object { $_ -match '^CM3VERSION\s+' })
if ($versionLines.Count -ne 1) {
    throw 'The source must contain one CM3VERSION line in scripts\version.'
}
$versionMatch = [regex]::Match($versionLines[0], '^CM3VERSION\s+(d\d+\.\d+\.\d+)$')
if (-not $versionMatch.Success -or $versionMatch.Groups[1].Value -ne $ReleaseTag) {
    throw "The source version does not match $ReleaseTag."
}
if (-not $AllowUntaggedSource) {
    $tagCommit = (& git -C $SourceRoot rev-parse ($ReleaseTag + '^{commit}')).Trim()
    if ($LASTEXITCODE -ne 0 -or $sourceCommit -ne $tagCommit) {
        throw "Source HEAD must be the $ReleaseTag tag commit."
    }
}

$compilerVersion = & $compiler -version 2>&1 | Out-String
if ($LASTEXITCODE -ne 0 -or
    $compilerVersion -notmatch [regex]::Escape("version $ReleaseTag") -or
    $compilerVersion -notmatch ('revision:\s+' + [regex]::Escape($sourceCommit)) -or
    $compilerVersion -notmatch 'target:\s+AMD64_NT') {
    throw 'The installed compiler does not match the release tag, revision, and AMD64_NT target.'
}

if (-not $VCRedistPath) {
    $visualStudioRoots = @(
        (Join-Path $env:ProgramFiles 'Microsoft Visual Studio')
        (Join-Path ${env:ProgramFiles(x86)} 'Microsoft Visual Studio')
    )
    $redistCandidates = @(
        foreach ($visualStudioRoot in $visualStudioRoots) {
            $redistPattern = Join-Path $visualStudioRoot '*\*\VC\Redist\MSVC\*\vc_redist.x64.exe'
            Get-ChildItem -Path $redistPattern -File -ErrorAction SilentlyContinue
        }
    )
    $VCRedistPath = $redistCandidates |
        Sort-Object { [version] $_.VersionInfo.ProductVersion } -Descending |
        Select-Object -First 1 -ExpandProperty FullName
}
if (-not $VCRedistPath -or -not (Test-Path -LiteralPath $VCRedistPath)) {
    throw 'No x64 Visual C++ redistributable was found. Pass -VCRedistPath.'
}
$VCRedistPath = (Resolve-Path -LiteralPath $VCRedistPath).Path

$redistSignature = Get-AuthenticodeSignature -LiteralPath $VCRedistPath
if ($redistSignature.Status -ne 'Valid' -or
    $redistSignature.SignerCertificate.Subject -notmatch 'O=Microsoft Corporation') {
    throw 'The Visual C++ redistributable needs a valid Microsoft signature.'
}

$redistVersion = (Get-Item -LiteralPath $VCRedistPath).VersionInfo.ProductVersion
if (-not ($redistVersion -as [version])) {
    throw 'The Visual C++ redistributable has no valid product version.'
}

$stageParent = [System.IO.Path]::GetFullPath([System.IO.Path]::GetTempPath()).TrimEnd('\')
$stageRoot = Join-Path $stageParent ('cm3-installer-' + [guid]::NewGuid().ToString('N'))
$stageRoot = [System.IO.Path]::GetFullPath($stageRoot)
$stageCm3 = Join-Path $stageRoot 'cm3'

New-Item -ItemType Directory -Path $stageCm3 -Force | Out-Null
New-Item -ItemType Directory -Path $OutputDir -Force | Out-Null

try {
    & robocopy.exe $Cm3Root $stageCm3 /E /COPY:DAT /DCOPY:DAT /R:2 /W:1 /NFL /NDL /NJH /NJS | Out-Null
    if ($LASTEXITCODE -ge 8) {
        throw "CM3 staging failed with robocopy exit code $LASTEXITCODE."
    }

    $noticePath = Join-Path $stageCm3 'license'
    $noticeRootPrefix = $NoticeRoot.TrimEnd('\') + '\'
    $noticeFiles = Get-ChildItem -Path (Join-Path $NoticeRoot '*') -Recurse -File -Include 'COPYRIGHT*', 'LICENSE*'
    foreach ($noticeFile in $noticeFiles) {
        $relativePath = $noticeFile.FullName.Substring($noticeRootPrefix.Length)
        $destination = Join-Path $noticePath $relativePath
        New-Item -ItemType Directory -Path (Split-Path -Parent $destination) -Force | Out-Null
        Copy-Item -LiteralPath $noticeFile.FullName -Destination $destination -Force
    }

    Copy-Item -LiteralPath $VCRedistPath -Destination (Join-Path $stageRoot 'vc_redist.x64.exe')

    $isccArguments = @(
        '--quiet'
        "-dAppVersion=$appVersion"
        "-dReleaseTag=$ReleaseTag"
        "-dSourceCommit=$sourceCommit"
        "-dStageDir=$stageRoot"
        "-dOutputDir=$OutputDir"
        (Join-Path $scriptRoot 'cm3-amd64.iss')
    )
    & $IsccPath @isccArguments
    if ($LASTEXITCODE -ne 0) {
        throw "Inno Setup compilation failed with exit code $LASTEXITCODE."
    }

    $installerName = "cm3-$ReleaseTag-AMD64_NT-setup.exe"
    $installerPath = Join-Path $OutputDir $installerName
    $hash = (Get-FileHash -LiteralPath $installerPath -Algorithm SHA256).Hash.ToLowerInvariant()
    $checksumFile = Join-Path $OutputDir "cm3-$ReleaseTag-AMD64_NT-setup.sha256"
    "$hash  $installerName" | Set-Content -LiteralPath $checksumFile -Encoding ascii

    [pscustomobject]@{
        Installer = $installerPath
        Bytes = (Get-Item -LiteralPath $installerPath).Length
        SHA256 = $hash
        SourceCommit = $sourceCommit
        VCRuntimeVersion = $redistVersion
        NoticeFiles = @($noticeFiles).Count
    }
}
finally {
    $stagePrefix = $stageParent + '\cm3-installer-'
    if ($stageRoot.StartsWith($stagePrefix, [System.StringComparison]::OrdinalIgnoreCase) -and
        (Test-Path -LiteralPath $stageRoot)) {
        Remove-Item -LiteralPath $stageRoot -Recurse -Force
    }
}
