@echo off
setlocal
set "STUDIO_ROOT=%~dp0"
if "%~1"=="" goto window
if /i not "%~1"=="--window" goto browser
if not "%~2"=="" goto browser
:window
start "" "%STUDIO_ROOT%electron\electron.exe" "%STUDIO_ROOT%app\desktop"
exit /b
:browser
set "R_HOME=%STUDIO_ROOT%runtime"
set "RHOME=%R_HOME%"
set "R_LIBS=%STUDIO_ROOT%library"
set "R_LIBS_USER=%R_LIBS%"
set "R_LIBS_SITE=%R_LIBS%"
set "R_ENVIRON="
set "R_ENVIRON_USER="
set "R_PROFILE="
set "R_PROFILE_USER="
set "R_DEFAULT_PACKAGES="
set "R_ARCH="
set "PATH=%R_HOME%\bin\x64;%SystemRoot%\System32;%SystemRoot%\System32\WindowsPowerShell\v1.0;%SystemRoot%;%LOCALAPPDATA%\Programs\Ollama"
pushd "%STUDIO_ROOT%app"
if "%~1"=="--smoke" (
    "%R_HOME%\bin\x64\Rscript.exe" --vanilla "%~2"
) else (
    "%R_HOME%\bin\x64\Rscript.exe" --vanilla run-app.R --desktop %*
)
set "STUDIO_STATUS=%ERRORLEVEL%"
popd
exit /b %STUDIO_STATUS%
