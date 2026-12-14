!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Display a 2D polynomial
!
! Display writes msg and the string of GetDisplayString to unitno
! (default: the screen).

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Polynomial2D_Class, ONLY: Polynomial2D_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(Polynomial2D_) :: obj
INTEGER(I4B) :: unitNo
INTEGER(I4B) :: degree(2, 2)

CALL e%SetQuietMode(math%yes)

! p = 1 + 2 x^2 y^3
degree(:, 1) = [0, 2]
degree(:, 2) = [0, 3]
CALL obj%Initiate(coeff=[1.0_DFP, 2.0_DFP], degree=degree, &
                  varname1="x", varname2="y")

OPEN (newunit=unitNo, status="SCRATCH", action="READWRITE")
CALL obj%Display(msg="p = ", unitno=unitNo)
REWIND (unitNo)

! Test 1: the output has the message and the monomial
BLOCK
  CHARACTER(256) :: line, iomsg
  INTEGER(I4B) :: iostat
  LOGICAL :: foundMsg, foundTerm
  foundMsg = .FALSE.
  foundTerm = .FALSE.
  readLines: DO
    READ (unitNo, "(A)", iostat=iostat, iomsg=iomsg) line
    IF (iostat .NE. 0) EXIT readLines
    foundMsg = foundMsg .OR. (INDEX(line, "p =") .GT. 0)
    foundTerm = foundTerm .OR. (INDEX(line, "x^2 y^3") .GT. 0)
  END DO readLines
  CALL OK(foundMsg, "message is written")
  CALL OK(foundTerm, "x^2 y^3 is written")
END BLOCK

CLOSE (unitNo)
CALL obj%DEALLOCATE()

END PROGRAM main
