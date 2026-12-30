@echo off
rem Builds enfor.exe on Windows with gfortran (or Intel ifx when "build ifx" is given).
cd /d "%~dp0src"
set SRC=r_math.f90 m_blob.f90 m_lib.f90 m_lib64.f90 m_lex.f90 m_dll.f90 m_code.f90 m_wasm.f90 m_arm64.f90 m_riscv64.f90 m_tidy.f90 m_riscv32.f90 m_macho.f90 m_emit.f90 m_x86.f90 m_rt.f90 m_expr.f90 m_const.f90 m_loop.f90 m_vec.f90 m_gen.f90 m_io.f90 m_opt.f90 m_wgsl.f90 m_msl.f90 m_gpu.f90 m_stmt.f90 m_kernel.f90 m_par.f90 m_generic.f90 enfor.f90
if "%1"=="ifx" (
  rem /heap-arrays: temporary arrays from 100 KB on do not go to the stack. The others: -0.0 and very small constants
  rem must stay what they are, otherwise the programs that enfor makes are different
  ifx /O2 /nologo /heap-arrays:100 /fp:precise /assume:minus0 /Qftz- %SRC% /exe:..\enfor.exe
) else (
  gfortran -O2 -static -o ..\enfor.exe %SRC%
)
cd ..
