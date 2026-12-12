!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Rewind an input file
!
! The test writes a file with two lines and reads it with an
! InputFile_.
!
! The tests check that:
!
! - after Rewind the next ReadLine gives the first line again,
! - Rewind resets the probe to a blank,
! - Rewind after the end of the file clears the end of file status.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE InputFile_Class, ONLY: InputFile_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "Rewind_test_1.txt"
TYPE(InputFile_) :: infile
TYPE(String) :: line

CALL e%SetQuietMode(math%yes)

CALL MakeInput(filename)
CALL infile%Initiate(filename=filename)
CALL infile%OPEN()

! Test 1: Rewind after two lines
BLOCK
  CALL infile%ReadLine(line)
  CALL infile%ReadLine(line)
  CALL infile%REWIND()
  CALL OK(infile%GetProbe() .EQ. " ", "Rewind: probe reset")
  CALL infile%ReadLine(line)
  CALL OK(line%chars() .EQ. "alpha", "Rewind: first line again")
END BLOCK

! Test 2: Rewind after the end of the file
BLOCK
  CALL infile%ReadLine(line)
  CALL infile%ReadLine(line)
  CALL OK(infile%IsEOF(), "Rewind: EOF reached")
  CALL infile%REWIND()
  CALL OK(.NOT. infile%IsEOF(), "Rewind: EOF cleared")
  CALL infile%ReadLine(line)
  CALL OK(line%chars() .EQ. "alpha", "Rewind: read after EOF")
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
  CLOSE (iunit)
END SUBROUTINE MakeInput

END PROGRAM main
