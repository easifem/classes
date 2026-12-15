!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Move two lines back in an input file
!
! The test reads two lines of a file and calls Backspace twice.
! The file is then before its first line.
!
! The tests check that:
!
! - the probe is blank after the second Backspace,
! - ReadLine gives both lines again, with their probes,
! - one more Backspace gives the probe of the first line.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE InputFile_Class, ONLY: InputFile_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "Backspace_test_2.txt"
TYPE(InputFile_) :: infile
TYPE(String) :: line

CALL e%SetQuietMode(math%yes)

CALL MakeInput(filename)
CALL infile%Initiate(filename=filename)
CALL infile%OPEN()

CALL infile%ReadLine(line)
CALL infile%ReadLine(line)

! Test 1: no line lies before the position after two calls
BLOCK
  CALL infile%BACKSPACE()
  CALL infile%BACKSPACE()
  CALL OK(infile%GetProbe() .EQ. " ", "two Backspace: blank probe")
END BLOCK

! Test 2: both lines are read again
BLOCK
  CALL infile%ReadLine(line)
  CALL OK(line%chars() .EQ. "alpha", "two Backspace: first line again")
  CALL OK(infile%GetProbe() .EQ. "a", "two Backspace: first probe")
  CALL infile%ReadLine(line)
  CALL OK(line%chars() .EQ. "beta", "two Backspace: second line again")
  CALL OK(infile%GetProbe() .EQ. "b", "two Backspace: second probe")
END BLOCK

! Test 3: the earlier probe is known again
BLOCK
  CALL infile%BACKSPACE()
  CALL OK(infile%GetProbe() .EQ. "a", "third Backspace: first probe")
END BLOCK

CALL infile%Clear(Delete=math%yes)

CONTAINS

! Writes the input file of the test
SUBROUTINE MakeInput(fname)
  CHARACTER(*), INTENT(IN) :: fname
  INTEGER(I4B) :: iunit

  OPEN (NEWUNIT=iunit, FILE=fname, STATUS="REPLACE", ACTION="WRITE")
  WRITE (iunit, "(A)") "alpha"
  WRITE (iunit, "(A)") "beta"
  WRITE (iunit, "(A)") "gamma"
  CLOSE (iunit)
END SUBROUTINE MakeInput

END PROGRAM main
