@echo off
setlocal
set "STUDIO_ROOT=%~dp0"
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
set "PATH=%R_HOME%\bin\x64;%SystemRoot%\System32;%SystemRoot%;%LOCALAPPDATA%\Programs\Ollama"
pushd "%STUDIO_ROOT%app"
if "%~1"=="--smoke" (
    "%R_HOME%\bin\x64\Rscript.exe" --vanilla "%~2"
) else (
    "%R_HOME%\bin\x64\Rscript.exe" --vanilla run-app.R --desktop %*
)
set "STUDIO_STATUS=%ERRORLEVEL%"
popd
exit /b %STUDIO_STATUS%
