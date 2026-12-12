!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Echo the lines read from an input file
!
! The test writes a file with three lines. An InputFile_ reads them
! and echoes some of them to a scratch file on unit 91.
!
! The tests check that:
!
! - SetEchoStat(.TRUE.) makes ReadLine write each line to the echo
!   unit,
! - SetEchoStat(.FALSE.) stops the echo.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE InputFile_Class, ONLY: InputFile_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "SetEchoStat_test_1.txt"
INTEGER(I4B), PARAMETER :: echoUnit = 91
TYPE(InputFile_) :: infile
TYPE(String) :: line
CHARACTER(80) :: echoed(10)
INTEGER(I4B) :: n

CALL e%SetQuietMode(math%yes)

CALL MakeInput(filename)
OPEN (UNIT=echoUnit, STATUS="SCRATCH", ACTION="READWRITE")

CALL infile%Initiate(filename=filename)
CALL infile%OPEN()
CALL infile%SetEchoUnit(echoUnit)

! echo on for the first two lines, off for the third
CALL infile%SetEchoStat(math%yes)
CALL infile%ReadLine(line)
CALL infile%ReadLine(line)
CALL infile%SetEchoStat(math%no)
CALL infile%ReadLine(line)

CALL ReadEcho(echoUnit, echoed, n)

! Test 1: echoed lines
BLOCK
  CALL OK(echoed(1) .EQ. "first", "SetEchoStat: first line echoed")
  CALL OK(echoed(2) .EQ. "second", "SetEchoStat: second line echoed")
END BLOCK

! Test 2: no echo after SetEchoStat(.FALSE.)
BLOCK
  CALL OK(n .EQ. 2, "SetEchoStat: third line not echoed")
END BLOCK

CALL infile%Clear(Delete=math%yes)

CONTAINS

! Writes the input file of the test
SUBROUTINE MakeInput(fname)
  CHARACTER(*), INTENT(IN) :: fname
  INTEGER(I4B) :: iunit

  OPEN (NEWUNIT=iunit, FILE=fname, STATUS="REPLACE", ACTION="WRITE")
  WRITE (iunit, "(A)") "first"
  WRITE (iunit, "(A)") "second"
  WRITE (iunit, "(A)") "third"
  CLOSE (iunit)
END SUBROUTINE MakeInput

! Reads all lines written to the echo unit, then closes it
SUBROUTINE ReadEcho(iunit, buf, nline)
  INTEGER(I4B), INTENT(IN) :: iunit
  CHARACTER(80), INTENT(OUT) :: buf(:)
  INTEGER(I4B), INTENT(OUT) :: nline
  CHARACTER(80) :: aline, msg
  INTEGER(I4B) :: ios

  REWIND (iunit)
  buf = ""
  nline = 0
  readLoop: DO
    READ (iunit, "(A)", IOSTAT=ios, IOMSG=msg) aline
    IF (ios .NE. 0) EXIT readLoop
    nline = nline + 1
    IF (nline .LE. SIZE(buf)) buf(nline) = aline
  END DO readLoop
  CLOSE (iunit)
END SUBROUTINE ReadEcho

END PROGRAM main
