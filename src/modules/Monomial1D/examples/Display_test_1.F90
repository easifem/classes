!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Display a 1D monomial to a file unit
!
! Display writes msg and the display string "varname^degree".

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE Monomial1D_Class, ONLY: Monomial1D
USE Monomial1D_Class, ONLY: Monomial1D_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(Monomial1D_) :: obj

CALL e%SetQuietMode(math%yes)

obj = Monomial1D(degree=2_I4B, varname="x")

! Test 1: msg and x^2 are written
BLOCK
  INTEGER(I4B) :: unitno, ios
  CHARACTER(256) :: line, iomsg
  CHARACTER(:), ALLOCATABLE :: txt

  OPEN (newunit=unitno, status="SCRATCH", action="READWRITE")
  CALL obj%Display(msg="monomial:", unitno=unitno)
  REWIND (unitno)
  txt = ""
  readloop: DO
    READ (unitno, "(A)", iostat=ios, iomsg=iomsg) line
    IF (ios .NE. 0) EXIT readloop
    txt = txt//" "//TRIM(ADJUSTL(line))
  END DO readloop
  CLOSE (unitno)

  CALL OK(INDEX(txt, "monomial:") .GT. 0, "msg is written")
  CALL OK(INDEX(txt, "x^2") .GT. 0, "x^2 is written")
END BLOCK

END PROGRAM main
