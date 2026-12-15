!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Testing Display method of IterationData class (name)
!
! Display the iteration data to a scratch file and look for the name of
! the iteration scheme in it.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE IterationData_Class, ONLY: IterationData_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(IterationData_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: Display prints the name
BLOCK
  INTEGER(I4B) :: unitNo

  CALL obj%Initiate(name="Picard")

  OPEN (NEWUNIT=unitNo, STATUS="SCRATCH", ACTION="READWRITE")
  CALL obj%Display("IterationData: ", unitNo=unitNo)
  CALL OK(HasText(unitNo, "name: Picard"), "Display: prints name")
  CLOSE (unitNo)
END BLOCK

! Test 2: Display works when the name is empty
BLOCK
  INTEGER(I4B) :: unitNo

  CALL obj%DEALLOCATE()

  OPEN (NEWUNIT=unitNo, STATUS="SCRATCH", ACTION="READWRITE")
  CALL obj%Display("IterationData: ", unitNo=unitNo)
  CALL OK(HasText(unitNo, "name:"), "Display: empty name")
  CLOSE (unitNo)
END BLOCK

CALL obj%DEALLOCATE()

CONTAINS

! True if a line of the file contains text
FUNCTION HasText(unitNo, text) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: unitNo
  !! unit number of the file
  CHARACTER(*), INTENT(IN) :: text
  !! text to look for
  LOGICAL(LGT) :: ans
  !! true if found

  CHARACTER(256) :: line
  CHARACTER(256) :: errMsg
  INTEGER(I4B) :: ios

  ans = math%no
  REWIND (unitNo)
  lines: DO
    READ (unitNo, "(A)", IOSTAT=ios, IOMSG=errMsg) line
    IF (ios .NE. 0) EXIT lines
    ans = INDEX(line, text) .GT. 0
    IF (ans) EXIT lines
  END DO lines
END FUNCTION HasText
END PROGRAM main
