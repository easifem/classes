!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Echo the lines of an input file to a NEWUNIT unit
!
! OPEN(NEWUNIT=...) returns a negative unit number. The test gives such
! a unit to SetEchoUnit and echoes a line to it.
!
! The tests check that:
!
! - an open NEWUNIT unit is stored without an error,
! - ReadLine echoes the line to this unit,
! - stdin is refused with an error.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_ERROR
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: stdin
USE InputFile_Class, ONLY: InputFile_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "SetEchoUnit_test_2.txt"
TYPE(InputFile_) :: infile
TYPE(String) :: line
INTEGER(I4B) :: nerr, echoUnit

CALL e%SetQuietMode(math%yes)
CALL e%SetStopOnError(math%no)

CALL MakeInput(filename)
OPEN (NEWUNIT=echoUnit, STATUS="SCRATCH", ACTION="READWRITE")
CALL infile%Initiate(filename=filename)
CALL infile%OPEN()

! Test 1: a NEWUNIT unit is accepted
BLOCK
  nerr = e%GetCounter(EXCEPTION_ERROR)
  CALL infile%SetEchoUnit(echoUnit)
  CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. nerr, &
          "SetEchoUnit: no error for NEWUNIT")
  CALL OK(infile%GetEchoUnit() .EQ. echoUnit, &
          "SetEchoUnit: NEWUNIT stored")
END BLOCK

! Test 2: the line is echoed to this unit
BLOCK
  CHARACTER(80) :: aline
  aline = ""
  CALL infile%SetEchoStat(math%yes)
  CALL infile%ReadLine(line)
  REWIND (echoUnit)
  READ (echoUnit, "(A)") aline
  CALL OK(aline .EQ. "first line", "SetEchoUnit: echo to NEWUNIT")
END BLOCK

! Test 3: stdin is refused
BLOCK
  nerr = e%GetCounter(EXCEPTION_ERROR)
  CALL infile%SetEchoUnit(stdin)
  CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. nerr + 1, &
          "SetEchoUnit: stdin raises an error")
  CALL OK(infile%GetEchoUnit() .EQ. echoUnit, &
          "SetEchoUnit: stdin not stored")
END BLOCK

CALL infile%Clear(Delete=math%yes)
CLOSE (echoUnit)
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
