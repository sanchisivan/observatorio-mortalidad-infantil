@echo off
rem Abre el Observatorio de Mortalidad Infantil en el navegador (http://127.0.0.1:7788)
cd /d "%~dp0"
set "RS=C:\Program Files\R\R-4.2.1\bin\Rscript.exe"
if not exist "%RS%" for /f "delims=" %%i in ('where Rscript 2^>nul') do set "RS=%%i"
if not exist "%RS%" (
  echo No se encontro R. Abri app.R en RStudio y apreta "Run App".
  pause
  exit /b 1
)
echo Abriendo el Observatorio... No cierres esta ventana mientras lo uses.
"%RS%" iniciar.R
pause
