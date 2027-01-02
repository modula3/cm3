@echo off

set "CM3_INSTALL=%~dp0"
set "CM3_TARGET=AMD64_NT"
set "M3CONFIG=%CM3_INSTALL%bin\cm3.cfg"

if not exist "%CM3_INSTALL%bin\cm3.exe" (
    echo CM3 compiler was not found in "%CM3_INSTALL%bin".
    goto failed
)
if not exist "%M3CONFIG%" (
    echo CM3 configuration was not found at "%M3CONFIG%".
    goto failed
)

set "VSWHERE=%ProgramFiles(x86)%\Microsoft Visual Studio\Installer\vswhere.exe"
if not exist "%VSWHERE%" (
    echo Visual Studio Installer was not found.
    echo Install Visual Studio or Build Tools with the C++ desktop workload.
    goto failed
)

set "VSROOT="
for /f "usebackq delims=" %%I in (`"%VSWHERE%" -latest -products * -requires Microsoft.VisualStudio.Component.VC.Tools.x86.x64 -property installationPath`) do set "VSROOT=%%I"
if not defined VSROOT (
    echo Visual Studio C++ x64 build tools were not found.
    echo Rerun CM3 Setup and select the Build Tools option.
    goto failed
)

set "VCVARS=%VSROOT%\VC\Auxiliary\Build\vcvars64.bat"
if not exist "%VCVARS%" (
    echo The Visual Studio x64 environment script was not found.
    goto failed
)

call "%VCVARS%" >nul
if errorlevel 1 (
    echo Visual Studio could not initialize its x64 C++ environment.
    goto failed
)
if /I not "%VSCMD_ARG_TGT_ARCH%"=="x64" (
    echo Visual Studio did not select the x64 C++ target.
    goto failed
)

set "PATH=%CM3_INSTALL%bin;%PATH%"
where cl >nul 2>nul
if errorlevel 1 (
    echo The C++ compiler is missing from this command prompt.
    goto failed
)

"%CM3_INSTALL%bin\cm3.exe" -version
if errorlevel 1 goto failed

echo CM3 x64 developer environment is ready.
if /I "%~1"=="--no-shell" exit /b 0
if /I "%~1"=="--check" exit /b 0
"%COMSPEC%" /k
exit /b 0

:failed
echo CM3 developer environment could not be prepared.
if /I "%~1"=="--no-shell" exit /b 1
if /I "%~1"=="--check" exit /b 1
pause
exit /b 1
