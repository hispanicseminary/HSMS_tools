@echo off
setlocal EnableDelayedExpansion
title Lanzador Editor PAGE-XML HTR (Modo Kiosko)

:: Carpeta actual donde reside este script
set "APP_DIR=%~dp0"

:: Buscar el fichero HTML del editor mas reciente en esta misma carpeta
set "HTML_FILE="
for %%F in ("%APP_DIR%editor_page_xml_htr*.html") do (
    set "HTML_FILE=%%~fF"
)

if "%HTML_FILE%"=="" (
    echo [ERROR] No se encontro ningun archivo editor_page_xml_htr*.html en:
    echo %APP_DIR%
    pause
    exit /b 1
)

:: Convertir barras invertidas a formato file:///
set "FILE_URL=%HTML_FILE:\=/%"
set "FILE_URL=file:///%FILE_URL%"

:: Localizar Google Chrome o Microsoft Edge
set "BROWSER="
if exist "%ProgramFiles%\Google\Chrome\Application\chrome.exe" (
    set "BROWSER=%ProgramFiles%\Google\Chrome\Application\chrome.exe"
) else if exist "%ProgramFiles(x86)%\Google\Chrome\Application\chrome.exe" (
    set "BROWSER=%ProgramFiles(x86)%\Google\Chrome\Application\chrome.exe"
) else if exist "%LocalAppData%\Google\Chrome\Application\chrome.exe" (
    set "BROWSER=%LocalAppData%\Google\Chrome\Application\chrome.exe"
) else if exist "%ProgramFiles(x86)%\Microsoft\Edge\Application\msedge.exe" (
    set "BROWSER=%ProgramFiles(x86)%\Microsoft\Edge\Application\msedge.exe"
) else if exist "%ProgramFiles%\Microsoft\Edge\Application\msedge.exe" (
    set "BROWSER=%ProgramFiles%\Microsoft\Edge\Application\msedge.exe"
)

if "%BROWSER%"=="" (
    echo [ERROR] No se encontro Google Chrome ni Microsoft Edge instalado.
    pause
    exit /b 1
)

:: Carpeta de perfil independiente para que --kiosk funcione aunque el navegador ya este abierto
set "PROFILE_DIR=%LOCALAPPDATA%\HTR_Editor_Kiosk_Profile"

:: Lanzar en modo Kiosko (para salir: Alt + F4)
start "" "%BROWSER%" --user-data-dir="%PROFILE_DIR%" --no-first-run --no-default-browser-check --kiosk "%FILE_URL%"

:: Alternativa Modo App a pantalla completa (descomentar si se prefiere usar ventanas del sistema sin bloqueo):
:: start "" "%BROWSER%" --user-data-dir="%PROFILE_DIR%" --no-first-run --app="%FILE_URL%" --start-fullscreen

exit /b 0