!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Set the output file of a file terminal
!
! The tests check that:
!
! - SetOutput stores the name without trailing blanks,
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
  CALL obj%SetOutput("figure.png  ")
  CALL OK(obj%output%chars() .EQ. "figure.png", "SetOutput: stored")
  CALL OK(obj%output%LEN() .EQ. 10, "SetOutput: no trailing blanks")
END BLOCK

! Test 2: a second call replaces the name
BLOCK
  CALL obj%SetOutput("figure.svg")
  CALL OK(obj%output%chars() .EQ. "figure.svg", "SetOutput: replaced")
END BLOCK

END PROGRAM main
