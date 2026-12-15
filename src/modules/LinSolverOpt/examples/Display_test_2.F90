!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Testing Display method of LinSolverOpt class without msg
!
! The argument msg is optional. Without it, Display writes the options
! and no message line before them.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE LinSolverOpt_Class, ONLY: LinSolverOpt_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(LinSolverOpt_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: not initiated object, the first line is isInitiated
BLOCK
  INTEGER(I4B) :: unitno
  CHARACTER(256) :: line

  OPEN (newunit=unitno, status="SCRATCH", action="READWRITE")
  CALL obj%Display(unitno=unitno)
  CALL ReadFirstLine(unitno, line)
  CLOSE (unitno)
  CALL OK(INDEX(line, "isInitiated") .EQ. 1, &
          "Display without msg, not initiated")
END BLOCK

! Test 2: initiated object, the first line is the engine
BLOCK
  INTEGER(I4B) :: unitno
  CHARACTER(256) :: line

  CALL obj%Initiate(engine="NATIVE_SERIAL")
  OPEN (newunit=unitno, status="SCRATCH", action="READWRITE")
  CALL obj%Display(unitno=unitno)
  CALL ReadFirstLine(unitno, line)
  CLOSE (unitno)
  CALL OK(INDEX(line, "engine: NATIVE_SERIAL") .EQ. 1, &
          "Display without msg, initiated")
END BLOCK

! Test 3: no arguments, on standard output
BLOCK
  CALL obj%Display()
  CALL OK(.TRUE., "Display without arguments")
END BLOCK

CALL obj%DEALLOCATE()

CONTAINS

! Reads the first line of the file that is not blank
SUBROUTINE ReadFirstLine(unitno, line)
  INTEGER(I4B), INTENT(IN) :: unitno
  !! unit number of the file
  CHARACTER(*), INTENT(OUT) :: line
  !! first line that is not blank, without leading blanks
  INTEGER(I4B) :: ios
  CHARACTER(256) :: iomsg

  REWIND (unitno)
  readLines: DO
    READ (unitno, "(A)", iostat=ios, iomsg=iomsg) line
    IF (ios .NE. 0) THEN
      line = ""
      EXIT readLines
    END IF
    IF (LEN_TRIM(line) .GT. 0) EXIT readLines
  END DO readLines
  line = ADJUSTL(line)
END SUBROUTINE ReadFirstLine

END PROGRAM main
