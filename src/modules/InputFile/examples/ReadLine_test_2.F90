!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: ReadLine reports a read error and returns
!
! The test opens an input file and then connects its unit again for
! writing only. Each READ from this unit fails with a positive IOSTAT.
! The test turns off stop-on-error to check what ReadLine does.
!
! The tests check that:
!
! - ReadLine raises one error and returns an empty line and a blank
!   probe,
! - the file can be read again after it is closed and opened.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_ERROR
USE GlobalData, ONLY: I4B
USE InputFile_Class, ONLY: InputFile_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "ReadLine_test_2.txt"
INTEGER(I4B), PARAMETER :: inputUnit = 92
TYPE(InputFile_) :: infile
TYPE(String) :: line
INTEGER(I4B) :: nerr

CALL e%SetQuietMode(math%yes)
CALL e%SetStopOnError(math%no)

CALL MakeInput(filename)
CALL infile%Initiate(filename=filename, unit=inputUnit)
CALL infile%OPEN()
CALL infile%ReadLine(line)
CALL OK(line%chars() .EQ. "first line", "ReadLine: before the error")

! Make the unit write only, so that each read fails
CLOSE (inputUnit)
OPEN (UNIT=inputUnit, FILE=filename, STATUS="OLD", ACTION="WRITE")

! Test 1: a read error is reported once, and ReadLine returns
BLOCK
  nerr = e%GetCounter(EXCEPTION_ERROR)
  CALL infile%ReadLine(line)
  CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. nerr + 1, &
          "ReadLine: read error raises one error")
  CALL OK(LEN_TRIM(line%chars()) .EQ. 0, "ReadLine: empty after error")
  CALL OK(infile%GetProbe() .EQ. " ", "ReadLine: blank probe after error")
  CALL OK(.NOT. infile%IsEOF(), "ReadLine: error is not EOF")
END BLOCK

! Test 2: the file is readable again after Close and Open
BLOCK
  CALL infile%CLOSE()
  CALL infile%OPEN()
  CALL infile%ReadLine(line)
  CALL OK(line%chars() .EQ. "first line", "ReadLine: after reopening")
END BLOCK

CALL infile%Clear(Delete=math%yes)
CALL e%SetStopOnError(math%yes)

CONTAINS

! Writes the input file of the test
SUBROUTINE MakeInput(fname)
  CHARACTER(*), INTENT(IN) :: fname
  INTEGER(I4B) :: iunit

  OPEN (NEWUNIT=iunit, FILE=fname, STATUS="REPLACE", ACTION="WRITE")
  WRITE (iunit, "(A)") "first line"
  WRITE (iunit, "(A)") "second line"
  CLOSE (iunit)
END SUBROUTINE MakeInput

END PROGRAM main
