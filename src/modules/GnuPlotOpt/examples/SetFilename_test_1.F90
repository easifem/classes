!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Set the name of the gnuplot script file
!
! The tests check that:
!
! - SetFilename stores the name without trailing blanks,
! - a second call replaces the name.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GnuPlotOpt_Class, ONLY: GnuPlotOpt_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(GnuPlotOpt_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: trailing blanks are removed
BLOCK
  CALL obj%SetFilename("results/plot1   ")
  CALL OK(obj%filename%chars() .EQ. "results/plot1", &
          "SetFilename: name stored")
  CALL OK(obj%filename%LEN() .EQ. 13, &
          "SetFilename: no trailing blanks")
END BLOCK

! Test 2: a second call replaces the name
BLOCK
  CALL obj%SetFilename("plot2")
  CALL OK(obj%filename%chars() .EQ. "plot2", "SetFilename: replaced")
END BLOCK

END PROGRAM main
