!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: Display OneDimQuadratureOpt with and without a message
!
! The test writes to a scratch file and reads its first line back.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: qpopt => TypeQuadratureOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE OneDimQuadratureOpt_Class, ONLY: OneDimQuadratureOpt_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(OneDimQuadratureOpt_) :: obj

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(quadratureType=qpopt%GaussLegendre, order=3_I4B)

! Test 1: without msg the output starts with the options
BLOCK
  INTEGER(I4B) :: unitNo
  CHARACTER(256) :: aline
  OPEN (NEWUNIT=unitNo, STATUS="SCRATCH", ACTION="READWRITE")
  CALL obj%Display(unitNo=unitNo)
  aline = FirstLine(unitNo)
  CLOSE (unitNo)
  CALL OK(INDEX(aline, "isOrder") .GT. 0, "no msg: options come first")
END BLOCK

! Test 2: with msg the output starts with the message
BLOCK
  INTEGER(I4B) :: unitNo
  CHARACTER(256) :: aline
  OPEN (NEWUNIT=unitNo, STATUS="SCRATCH", ACTION="READWRITE")
  CALL obj%Display(msg="my quadrature", unitNo=unitNo)
  aline = FirstLine(unitNo)
  CLOSE (unitNo)
  CALL OK(INDEX(aline, "my quadrature") .GT. 0, "msg: message comes first")
END BLOCK

! Test 3: all arguments absent, the output goes to the screen
BLOCK
  CALL obj%Display()
  CALL OK(math%yes, "no arguments: Display returns")
END BLOCK

CALL obj%DEALLOCATE()

CONTAINS

! Return the first line of the file that is not blank.
FUNCTION FirstLine(unitNo) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: unitNo
  !! unit number of an open file
  CHARACTER(256) :: ans
  !! first line that is not blank, blank if there is none
  CHARACTER(256) :: iomsg
  INTEGER(I4B) :: iostat

  ans = ""
  REWIND (unitNo)
  readLoop: DO
    READ (unitNo, "(A)", IOSTAT=iostat, IOMSG=iomsg) ans
    IF (iostat .NE. 0) THEN
      ans = ""
      EXIT readLoop
    END IF
    IF (LEN_TRIM(ans) .GT. 0) EXIT readLoop
  END DO readLoop
END FUNCTION FirstLine

END PROGRAM main
