$ErrorActionPreference = 'Stop'
$projectRoot = [System.IO.Path]::GetFullPath((Join-Path $PSScriptRoot '..'))
$rCommand = Get-Command Rscript.exe -ErrorAction SilentlyContinue
$rScript = if ($rCommand) { $rCommand.Source } else { $null }
if (-not $rScript) {
    $rFolders = Get-ChildItem -LiteralPath (Join-Path $env:ProgramFiles 'R') -Directory -ErrorAction SilentlyContinue |
        Sort-Object { try { [version]($_.Name -replace '^R-', '') } catch { [version]'0.0' } } -Descending
    foreach ($folder in $rFolders) {
        $candidate = Join-Path $folder.FullName 'bin\Rscript.exe'
        if (Test-Path -LiteralPath $candidate) { $rScript = $candidate; break }
    }
}
if (-not $rScript) { throw 'R is required to run CAfA. Install R and run scripts/setup.R first.' }
$logDirectory = Join-Path $projectRoot '.logs'
New-Item -Path $logDirectory -ItemType Directory -Force | Out-Null
$desktopRoot = Join-Path $projectRoot 'inst\desktop'
$desktopExecutable = Join-Path $desktopRoot 'node_modules\electron\dist\electron.exe'
if (-not (Test-Path -LiteralPath $desktopExecutable)) { throw 'Run scripts/setup-desktop.ps1 once before opening CAfA Desktop.' }
$nativeRScript = Join-Path (Split-Path $rScript -Parent) 'x64\Rscript.exe'
if (Test-Path -LiteralPath $nativeRScript) { $rScript = $nativeRScript }
$stamp = Get-Date -Format 'yyyyMMdd-HHmmss-fff'
$desktopArguments = @($desktopRoot, "--source=$projectRoot", "--rscript=$rScript", "--library=$(Join-Path $projectRoot '.library')") |
    ForEach-Object { '"{0}"' -f $_ }
Start-Process -FilePath $desktopExecutable -ArgumentList $desktopArguments `
    -WorkingDirectory $projectRoot -WindowStyle Hidden `
    -RedirectStandardOutput (Join-Path $logDirectory "$stamp-output.log") `
    -RedirectStandardError (Join-Path $logDirectory "$stamp-error.log") | Out-Null
