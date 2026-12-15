!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Echo without an echo unit does nothing
!
! The test switches the echo on but sets no echo unit.
!
! The tests check that:
!
! - ReadLine raises no error,
! - ReadLine still returns the line.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_ERROR
USE GlobalData, ONLY: I4B
USE InputFile_Class, ONLY: InputFile_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "SetEchoStat_test_2.txt"
TYPE(InputFile_) :: infile
TYPE(String) :: line
INTEGER(I4B) :: nerr

CALL e%SetQuietMode(math%yes)
CALL e%SetStopOnError(math%no)

CALL MakeInput(filename)
CALL infile%Initiate(filename=filename)
CALL infile%OPEN()

! Test 1: echo is on, but there is no echo unit
BLOCK
  CALL infile%SetEchoStat(math%yes)
  nerr = e%GetCounter(EXCEPTION_ERROR)
  CALL infile%ReadLine(line)
  CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. nerr, &
          "SetEchoStat: no error without echo unit")
  CALL OK(line%chars() .EQ. "first line", &
          "SetEchoStat: line read without echo unit")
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
  CLOSE (iunit)
END SUBROUTINE MakeInput

END PROGRAM main
