# Install unity-merge on Windows: download the latest release into
# %LOCALAPPDATA%\Programs\unity-merge and add that folder to your PATH.
#
#   irm https://raw.githubusercontent.com/Vierre3/unity-merge/main/install.ps1 | iex
$ErrorActionPreference = 'Stop'

$repo = if ($env:UNITY_MERGE_REPO) { $env:UNITY_MERGE_REPO } else { 'Vierre3/unity-merge' }
$dir = Join-Path $env:LOCALAPPDATA 'Programs\unity-merge'
$exe = Join-Path $dir 'unity-merge.exe'

New-Item -ItemType Directory -Force -Path $dir | Out-Null
Invoke-WebRequest "https://github.com/$repo/releases/latest/download/unity-merge-windows-x86_64.exe" -OutFile $exe
Write-Host "Installed $(& $exe --version) in $dir"

$path = [Environment]::GetEnvironmentVariable('Path', 'User')
if (-not (($path -split ';') -contains $dir)) {
    [Environment]::SetEnvironmentVariable('Path', "$path;$dir", 'User')
    Write-Host "Added $dir to your PATH: open a new terminal to use it."
}
Write-Host "Then run 'unity-merge install' in a Unity repository, or 'unity-merge install --global' once for all of them."
