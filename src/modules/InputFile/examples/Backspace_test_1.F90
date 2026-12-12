!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Move one line back in an input file
!
! The test writes a file with three lines and reads it with an
! InputFile_.
!
! The tests check that, after reading two lines:
!
! - Backspace sets the probe to the first character of the first line,
! - the next ReadLine gives the second line again and its probe.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE InputFile_Class, ONLY: InputFile_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "Backspace_test_1.txt"
TYPE(InputFile_) :: infile
TYPE(String) :: line

CALL e%SetQuietMode(math%yes)

CALL MakeInput(filename)
CALL infile%Initiate(filename=filename)
CALL infile%OPEN()

CALL infile%ReadLine(line)
CALL infile%ReadLine(line)

! Test 1: the probe goes back to the first line
BLOCK
  CALL OK(infile%GetProbe() .EQ. "b", "before Backspace: probe")
  CALL infile%BACKSPACE()
  CALL OK(infile%GetProbe() .EQ. "a", "Backspace: probe of first line")
END BLOCK

! Test 2: the second line is read again
BLOCK
  CALL infile%ReadLine(line)
  CALL OK(line%chars() .EQ. "beta", "Backspace: second line again")
  CALL OK(infile%GetProbe() .EQ. "b", "Backspace: probe after read")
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
