!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Print an ultraspherical space with Display
!
! Display writes the domain and lambda of the space to a unit. The test
! writes to a scratch file and reads the text back.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE UltrasphericalSpace1D_Class, ONLY: UltrasphericalSpace1D
USE UltrasphericalSpace1D_Class, ONLY: UltrasphericalSpace1D_
IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: the output shows the domain and lambda
BLOCK
  TYPE(UltrasphericalSpace1D_) :: obj
  CHARACTER(:), ALLOCATABLE :: txt

  obj = UltrasphericalSpace1D(lambda=1.0_DFP)
  txt = DisplayText(obj)
  CALL OK(INDEX(txt, "domain=") .GT. 0, "domain is shown")
  CALL OK(INDEX(txt, "lambda=") .GT. 0, "lambda is shown")
  CALL obj%DEALLOCATE()
END BLOCK

CONTAINS

! Returns the output of Display as one line of text
FUNCTION DisplayText(space) RESULT(ans)
  CLASS(UltrasphericalSpace1D_), INTENT(INOUT) :: space
  CHARACTER(:), ALLOCATABLE :: ans
  CHARACTER(512) :: line, iomsg
  INTEGER(I4B) :: unitno, ios

  OPEN (NEWUNIT=unitno, STATUS="SCRATCH", FORM="FORMATTED", &
        ACTION="READWRITE")
  CALL space%Display("space", unitno=unitno)
  REWIND (unitno)
  ans = ""
  readloop: DO
    READ (unitno, "(A)", IOSTAT=ios, IOMSG=iomsg) line
    IF (ios .NE. 0) EXIT readloop
    ans = ans//TRIM(line)//" "
  END DO readloop
  CLOSE (unitno)
END FUNCTION DisplayText

END PROGRAM main
