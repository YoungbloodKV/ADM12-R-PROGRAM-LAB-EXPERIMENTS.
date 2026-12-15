@echo off
cd /d "%~dp0"
Rscript "Experiment_18_Multivariate_Matrix_Plots.R" > Output.txt 2>&1
set "RC=%ERRORLEVEL%"
type Output.txt
if not "%RC%"=="0" echo Execution failed. Check Output.txt.
pause
exit /b %RC%
