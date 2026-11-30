$ErrorActionPreference = 'Stop'
$desktopRoot = Join-Path (Split-Path $PSScriptRoot -Parent) 'inst\desktop'
$pnpm = Get-Command pnpm.cmd -ErrorAction SilentlyContinue
if (-not $pnpm) { $pnpm = Get-Command pnpm -ErrorAction Stop }
Push-Location $desktopRoot
try {
    & $pnpm.Source install
    if ($LASTEXITCODE -ne 0) { throw 'Electron runtime setup failed.' }
    & $pnpm.Source exec electron --version
    if ($LASTEXITCODE -ne 0) { throw 'Electron did not install correctly.' }
} finally { Pop-Location }

# A direct shortcut avoids depending on the optional Windows VBScript host.
$projectRoot = Split-Path $PSScriptRoot -Parent
$rFolders = Get-ChildItem -LiteralPath (Join-Path $env:ProgramFiles 'R') -Directory |
    Sort-Object { try { [version]($_.Name -replace '^R-', '') } catch { [version]'0.0' } } -Descending
$rScript = $null
foreach ($folder in $rFolders) {
    $candidate = Join-Path $folder.FullName 'bin\x64\Rscript.exe'
    if (Test-Path -LiteralPath $candidate) { $rScript = $candidate; break }
}
if (-not $rScript) { throw 'Rscript.exe was not found.' }
$shortcutShell = New-Object -ComObject WScript.Shell
$shortcut = $shortcutShell.CreateShortcut((Join-Path $projectRoot 'CAfA.lnk'))
$shortcut.TargetPath = Join-Path $desktopRoot 'node_modules\electron\dist\electron.exe'
$shortcut.Arguments = (@($desktopRoot,"--source=$projectRoot","--rscript=$rScript","--library=$(Join-Path $projectRoot '.library')") |
    ForEach-Object { '"{0}"' -f $_ }) -join ' '
$shortcut.WorkingDirectory = $projectRoot
$shortcut.Description = 'CAfA - Conditional Analysis for All'
$shortcut.Save()
