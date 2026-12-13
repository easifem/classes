!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Clear an input file
!
! The test writes a file with one line and reads it with an
! InputFile_ that echoes the lines it reads.
!
! The tests check that:
!
! - Clear closes the file and resets echo status, echo unit and probe,
! - the object can be initiated again after Clear,
! - Clear with Delete=.TRUE. deletes the file.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE InputFile_Class, ONLY: InputFile_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "Clear_test_1.txt"
INTEGER(I4B), PARAMETER :: echoUnit = 91
TYPE(InputFile_) :: infile
TYPE(String) :: line

CALL e%SetQuietMode(math%yes)

CALL MakeInput(filename)
OPEN (UNIT=echoUnit, STATUS="SCRATCH", ACTION="READWRITE")

CALL infile%Initiate(filename=filename)
CALL infile%OPEN()
CALL infile%SetEchoUnit(echoUnit)
CALL infile%SetEchoStat(math%yes)
CALL infile%ReadLine(line)

! Test 1: Clear resets the object
BLOCK
  CALL infile%Clear()
  CALL OK(.NOT. infile%IsOpen(), "Clear: file closed")
  CALL OK(.NOT. infile%IsInitiated(), "Clear: not initiated")
  CALL OK(.NOT. infile%GetEchoStat(), "Clear: echo status reset")
  CALL OK(infile%GetEchoUnit() .EQ. -1, "Clear: echo unit reset")
  CALL OK(infile%GetProbe() .EQ. " ", "Clear: probe reset")
END BLOCK

! Test 2: the file is kept, and the object can be initiated again
BLOCK
  LOGICAL :: isthere
  INQUIRE (FILE=filename, EXIST=isthere)
  CALL OK(isthere, "Clear: file kept")
  CALL infile%Initiate(filename=filename)
  CALL infile%OPEN()
  CALL infile%ReadLine(line)
  CALL OK(line%chars() .EQ. "only line", "Clear: initiate again")
END BLOCK

! Test 3: Clear with Delete removes the file
BLOCK
  LOGICAL :: isthere
  CALL infile%Clear(Delete=math%yes)
  INQUIRE (FILE=filename, EXIST=isthere)
  CALL OK(.NOT. isthere, "Clear: file deleted")
END BLOCK

CLOSE (echoUnit)

CONTAINS

! Writes the input file of the test
SUBROUTINE MakeInput(fname)
  CHARACTER(*), INTENT(IN) :: fname
  INTEGER(I4B) :: iunit

  OPEN (NEWUNIT=iunit, FILE=fname, STATUS="REPLACE", ACTION="WRITE")
  WRITE (iunit, "(A)") "only line"
  CLOSE (iunit)
END SUBROUTINE MakeInput

END PROGRAM main
