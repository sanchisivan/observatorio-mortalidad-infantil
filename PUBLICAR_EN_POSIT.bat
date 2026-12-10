@echo off
rem Publica el Observatorio en Posit Connect Cloud (cuenta sanchisivan).
cd /d "%~dp0"
set "RS=C:\Program Files\R\R-4.2.1\bin\Rscript.exe"
if not exist "%RS%" for /f "delims=" %%i in ('where Rscript 2^>nul') do set "RS=%%i"
if not exist "%RS%" (
  echo No se encontro R.
  pause
  exit /b 1
)
echo Publicando el Observatorio en Posit Connect Cloud...
"%RS%" publicar_posit.R
echo.
pause
