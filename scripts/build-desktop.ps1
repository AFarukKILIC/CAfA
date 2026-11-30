# Build the Windows x64 NSIS installer with bundled Electron and R.
param([string]$Rscript)
$ErrorActionPreference = 'Stop'
$projectRoot = Split-Path $PSScriptRoot -Parent
$desktopRoot = Join-Path $projectRoot 'inst\desktop'
$electron = Join-Path $desktopRoot 'node_modules\electron\dist'
$builder = Join-Path $desktopRoot 'node_modules\.bin\electron-builder.cmd'
if (-not (Test-Path -LiteralPath (Join-Path $electron 'electron.exe')) -or
    -not (Test-Path -LiteralPath $builder)) {
    throw 'Install the Electron runtime with scripts/setup-desktop.ps1 first.'
}

if (-not $Rscript) {
    $command = Get-Command Rscript.exe -ErrorAction SilentlyContinue
    if ($command) { $Rscript = $command.Source }
}
if (-not $Rscript) {
    $Rscript = Get-ChildItem -LiteralPath (Join-Path $env:ProgramFiles 'R') -Directory |
        Sort-Object { try { [version]($_.Name -replace '^R-', '') } catch { [version]'0.0' } } -Descending |
        ForEach-Object { Join-Path $_.FullName 'bin\x64\Rscript.exe' } |
        Where-Object { Test-Path -LiteralPath $_ } | Select-Object -First 1
}
if (-not $Rscript) { throw 'R x64 is required to build CAfA Desktop.' }
$Rscript = (Resolve-Path -LiteralPath $Rscript).Path
$env:LC_ALL = 'English_United States.utf8'
$rHome = & $Rscript --vanilla -e "cat(R.home())"
if ($LASTEXITCODE -ne 0) { throw 'Could not locate R home.' }
$rCmd = Join-Path $rHome 'bin\x64\Rcmd.exe'
if (-not (Test-Path -LiteralPath $rCmd)) { throw 'R x64 is required to build CAfA Desktop.' }

function Copy-Directory($source, $destination, $options = @()) {
    & robocopy.exe $source $destination /E /R:2 /W:1 /NJH /NJS /NFL /NDL /NP @options
    if ($LASTEXITCODE -ge 8) { throw "Copy failed for $source (robocopy $LASTEXITCODE)." }
}

$metadata = Get-Content -LiteralPath (Join-Path $desktopRoot 'package.json') -Raw | ConvertFrom-Json
$stamp = Get-Date -Format 'yyyyMMdd-HHmmss-fff'
$output = Join-Path $projectRoot '.build\installers'
$staging = Join-Path ([System.IO.Path]::GetTempPath()) "cafa-setup-$stamp"
$library = Join-Path $staging 'library'
$runtime = Join-Path $staging 'runtime\R'
$sourceRoot = Join-Path $staging 'source\CAfA'

New-Item -ItemType Directory -Path $sourceRoot -Force | Out-Null
foreach ($directory in @('R', 'man', 'inst')) {
    Copy-Directory (Join-Path $projectRoot $directory) (Join-Path $sourceRoot $directory) @('/XD', 'node_modules', '.pnpm-store')
}
foreach ($file in @('DESCRIPTION', 'NAMESPACE', 'README.md', 'NEWS.md', 'LICENSE', 'LICENSE.md')) {
    $sourceFile = Join-Path $projectRoot $file
    if (Test-Path -LiteralPath $sourceFile) { Copy-Item -LiteralPath $sourceFile -Destination $sourceRoot }
}

New-Item -ItemType Directory -Path $library -Force | Out-Null
Copy-Directory $rHome $runtime @('/XF', 'unins*.exe', 'unins*.dat')
& $Rscript --vanilla (Join-Path $PSScriptRoot 'bundle-desktop-library.R') $projectRoot $library
if ($LASTEXITCODE -ne 0) { throw 'R dependency bundling failed.' }

Push-Location -LiteralPath $staging
try {
    & $rCmd build --no-manual $sourceRoot
    if ($LASTEXITCODE -ne 0) { throw 'CAfA source package build failed.' }
    $source = Get-ChildItem -Filter 'CAfA_*.tar.gz' -File | Select-Object -First 1
    $env:R_LIBS = $library
    & $rCmd INSTALL "--library=$library" $source.FullName
    if ($LASTEXITCODE -ne 0) { throw 'Bundled CAfA installation failed.' }
} finally {
    Pop-Location
}

$env:CAFA_DESKTOP_STAGING = $staging
Push-Location -LiteralPath $desktopRoot
try {
    & $builder --config electron-builder.cjs --win nsis --x64 --publish never
    if ($LASTEXITCODE -ne 0) { throw 'NSIS installer build failed.' }
} finally {
    Pop-Location
}

$installerName = "CAfA-Setup-$($metadata.version).exe"
New-Item -ItemType Directory -Path $output -Force | Out-Null
Copy-Item -LiteralPath (Join-Path $staging "dist\$installerName") -Destination $output -Force
Write-Output "Windows installer: $(Join-Path $output $installerName)"
