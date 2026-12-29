@echo off
rem Compiles the compiler with itself, twice, and compares the results.
rem   self\enfor.exe   made by the present enfor.exe
rem   self\gen3.exe     made by self\enfor.exe - must be the same, byte for byte
rem   self\m_lib64.f90  the runtime library lib\*.f90 - must be the same as src\m_lib64.f90
rem   self\enfor32.exe the compiler as a 32-bit program
rem   dos\enfor.exe    the compiler as a DOS program
cd /d "%~dp0"
if not exist self mkdir self
if not exist dos mkdir dos
cd src
..\enfor -v -o ..\self\enfor.exe @files.txt
if errorlevel 1 goto end
..\self\enfor -v -o ..\self\gen3.exe @files.txt
if errorlevel 1 goto end
fc /b ..\self\enfor.exe ..\self\gen3.exe
..\self\enfor -library -o ..\self\m_lib64.f90 ..\lib\r_num.f90 ..\lib\r_io.f90 ..\lib\r_mem.f90 r_math.f90
fc ..\self\m_lib64.f90 m_lib64.f90
..\self\enfor -v -32 -o ..\self\enfor32.exe @files.txt
..\self\enfor -v -dos -o ..\dos\enfor.exe @files.txt
:end
cd ..
