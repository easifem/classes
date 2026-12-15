!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Display an XMLFile with a message
!
! Display writes msg at the start of the first line, before the state of
! the object. This test writes to a scratch file and reads the first
! line back.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE XMLFile_Class, ONLY: XMLFile_
IMPLICIT NONE

TYPE(XMLFile_) :: obj
CHARACTER(256) :: line

CALL e%SetQuietMode(math%yes)

! Test 1: an object that is not initiated
CALL GetFirstLine(line)
CALL OK(INDEX(line, "my file") .GT. 0, &
        "Display (not initiated): msg is printed")
CALL OK(INDEX(line, "XMLFile is not Initiated") .GT. &
        INDEX(line, "my file"), &
        "Display (not initiated): state is after msg")

! Test 2: an initiated object
CALL obj%Initiate(filename="./XMLFile_data_1.xml", mode="READ")
CALL GetFirstLine(line)
CALL OK(INDEX(line, "my file") .GT. 0, &
        "Display (initiated): msg is printed")
CALL OK(INDEX(line, "XMLFile is Initiated") .GT. &
        INDEX(line, "my file"), &
        "Display (initiated): state is after msg")

CALL obj%DEALLOCATE()

CONTAINS

! Displays obj on a scratch file and returns the first line
SUBROUTINE GetFirstLine(ans)
  CHARACTER(LEN=*), INTENT(OUT) :: ans
    !! first line written by Display
  INTEGER(I4B) :: unitNo

  OPEN (NEWUNIT=unitNo, STATUS="SCRATCH", FORM="FORMATTED", &
        ACTION="READWRITE")
  CALL obj%Display(msg="my file", unitNo=unitNo)
  REWIND (unitNo)
  READ (unitNo, "(A)") ans
  CLOSE (unitNo)
END SUBROUTINE GetFirstLine

END PROGRAM main
