$ErrorActionPreference = 'Stop'
Set-Location (Join-Path $PSScriptRoot '../..')
$version = (Select-String -Path 'analysis/DESCRIPTION' -Pattern '^Version:\s*(.+)$').Matches[0].Groups[1].Value.Trim()
$setup = (Resolve-Path "dist/scrna-studio-$version-windows-x64.exe").Path
$target = Join-Path ([System.IO.Path]::GetTempPath()) "scRNA Studio Smoke $PID"
try {
    $process = Start-Process -FilePath $setup -Wait -PassThru -ArgumentList @(
        '/VERYSILENT', '/SUPPRESSMSGBOXES', '/NORESTART', '/MERGETASKS=!desktopicon', "/DIR=`"$target`"")
    if ($process.ExitCode -ne 0) { throw "Installer failed with exit code $($process.ExitCode)" }
    $env:R_LIBS_USER = 'C:\invalid-r-library'
    $env:R_PROFILE_USER = 'C:\invalid-r-profile'
    $env:SCRNA_STUDIO_VERIFY_CUDA_DIR = (Resolve-Path 'dist').Path
    & "$target/launch.cmd" --smoke (Resolve-Path 'packaging/smoke.R').Path
    if ($LASTEXITCODE -ne 0) { throw "Installed runtime smoke test failed with exit code $LASTEXITCODE" }
    if ($env:STUDIO_TEST_DESKTOP -eq '1') {
        $programs = [Environment]::GetFolderPath('Programs')
        $shell = New-Object -ComObject WScript.Shell
        $shortcut = $shell.CreateShortcut((Join-Path $programs 'scRNA Studio.lnk'))
        $env:STUDIO_ELECTRON = Join-Path $target 'electron\electron.exe'
        $env:STUDIO_DESKTOP = Join-Path $target 'app\desktop'
        if ($shortcut.TargetPath -ne $env:STUDIO_ELECTRON -or $shortcut.Arguments.Trim('"') -ne $env:STUDIO_DESKTOP) {
            throw 'The Start menu shortcut must launch the installed desktop window.'
        }
        & node tests/browser/desktop.cjs
        if ($LASTEXITCODE -ne 0) { throw "Desktop window test failed with exit code $LASTEXITCODE" }
    }
} finally {
    Remove-Item -Recurse -Force $target -ErrorAction SilentlyContinue
}
