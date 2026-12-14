!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Display a 3D monomial to a file unit
!
! Display writes the message and the display string of the monomial.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE Monomial3D_Class, ONLY: Monomial3D
USE Monomial3D_Class, ONLY: Monomial3D_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(Monomial3D_) :: obj

CALL e%SetQuietMode(math%yes)

obj = Monomial3D(n1=2, n2=1, n3=3, varname1="x", varname2="y", &
                 varname3="z")

! Test 1: the output holds the message and the monomial
BLOCK
  INTEGER(I4B) :: unitno, ios
  CHARACTER(256) :: line, iomsg
  CHARACTER(2048) :: alltext
  OPEN (newunit=unitno, status="SCRATCH", action="READWRITE")
  CALL obj%Display(msg="f = ", unitno=unitno)
  REWIND (unitno)
  alltext = ""
  readloop: DO
    READ (unitno, "(A)", iostat=ios, iomsg=iomsg) line
    IF (ios .NE. 0) EXIT readloop
    alltext = TRIM(alltext)//" "//TRIM(ADJUSTL(line))
  END DO readloop
  CALL OK(INDEX(alltext, "f =") .GT. 0, "message is written")
  CALL OK(INDEX(alltext, "x^2 y^1 z^3") .GT. 0, "monomial is written")
  CLOSE (unitno)
END BLOCK

END PROGRAM main
