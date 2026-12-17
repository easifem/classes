!> author: Shion Shimizu
! date: 2026-12-17
! summary: A blank command counts as an empty command
!
! The tests check that a command made of blanks clears the command and
! turns off runAfterWrite, as `SetCommandLine("")` does.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GnuPlotOpt_Class, ONLY: GnuPlotOpt_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(GnuPlotOpt_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: a blank command
BLOCK
  CALL obj%SetCommandLine("gnuplot")
  CALL obj%SetCommandLine("   ")
  CALL OK(obj%commandline%LEN() .EQ. 0, "blank: command cleared")
  CALL OK(.NOT. obj%runAfterWrite, "blank: runAfterWrite off")
END BLOCK

END PROGRAM main
