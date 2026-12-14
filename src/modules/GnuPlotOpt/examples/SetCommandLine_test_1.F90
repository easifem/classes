!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Set the command that runs the gnuplot script
!
! The tests check that:
!
! - a non-empty command is stored and turns on runAfterWrite,
! - an empty command clears the command and turns off runAfterWrite.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GnuPlotOpt_Class, ONLY: GnuPlotOpt_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(GnuPlotOpt_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: a non-empty command
BLOCK
  obj%runAfterWrite = .FALSE.
  CALL obj%SetCommandLine("gnuplot -p  ")
  CALL OK(obj%commandline%chars() .EQ. "gnuplot -p", &
          "SetCommandLine: command stored")
  CALL OK(obj%runAfterWrite, "SetCommandLine: runAfterWrite on")
END BLOCK

! Test 2: an empty command
BLOCK
  CALL obj%SetCommandLine("")
  CALL OK(obj%commandline%LEN() .EQ. 0, &
          "SetCommandLine: command cleared")
  CALL OK(.NOT. obj%runAfterWrite, "SetCommandLine: runAfterWrite off")
END BLOCK

END PROGRAM main
