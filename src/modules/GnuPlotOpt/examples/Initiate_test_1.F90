!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Initiate the gnuplot options
!
! Initiate has an empty body today. The test checks that it can be
! called and that it keeps the options already set.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GnuPlotOpt_Class, ONLY: GnuPlotOpt_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(GnuPlotOpt_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: Initiate keeps the options already set
BLOCK
  CALL obj%SetFilename("my_plot")
  CALL obj%Initiate()
  CALL OK(obj%filename%chars() .EQ. "my_plot", "Initiate: filename kept")
  CALL OK(obj%useDefaultPreset, "Initiate: default preset kept")
END BLOCK

END PROGRAM main
