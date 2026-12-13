!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Display a 2D monomial
!
! Display writes msg and the string of GetDisplayString, for example
! "x^2 y^3", to unitno (default: the screen).

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE Monomial2D_Class, ONLY: Monomial2D_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(Monomial2D_) :: obj
INTEGER(I4B) :: unitNo

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(n1=2, n2=3, varname1="x", varname2="y")

OPEN (newunit=unitNo, status="SCRATCH", action="READWRITE")
CALL obj%Display(msg="f = ", unitno=unitNo)
REWIND (unitNo)

! Test 1: the output has the monomial
BLOCK
  CHARACTER(256) :: line, iomsg
  INTEGER(I4B) :: iostat
  LOGICAL :: found
  found = .FALSE.
  readLines: DO
    READ (unitNo, "(A)", iostat=iostat, iomsg=iomsg) line
    IF (iostat .NE. 0) EXIT readLines
    found = found .OR. (INDEX(line, "x^2 y^3") .GT. 0)
  END DO readLines
  CALL OK(found, "x^2 y^3 is written")
END BLOCK

CLOSE (unitNo)
END PROGRAM main
