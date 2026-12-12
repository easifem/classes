!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Read the lines of an input file one by one
!
! The test writes a file with four lines: a comment, an empty line,
! a short line and a line of 300 characters. An InputFile_ reads it.
!
! The tests check that:
!
! - ReadLine returns each line and sets the probe to its first
!   character,
! - an empty line gives an empty string and a blank probe,
! - a line longer than the 256 character buffer is read in full,
! - a read after the last line sets the end of file status.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE InputFile_Class, ONLY: InputFile_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "ReadLine_test_1.txt"
TYPE(InputFile_) :: infile
TYPE(String) :: line

CALL e%SetQuietMode(math%yes)

CALL MakeInput(filename)
CALL infile%Initiate(filename=filename)
CALL infile%OPEN()

! Test 1: a comment line
BLOCK
  CALL infile%ReadLine(line)
  CALL OK(line%chars() .EQ. "# comment", "ReadLine: comment line")
  CALL OK(infile%GetProbe() .EQ. "#", "ReadLine: probe of comment")
END BLOCK

! Test 2: an empty line
BLOCK
  CALL infile%ReadLine(line)
  CALL OK(LEN_TRIM(line%chars()) .EQ. 0, "ReadLine: empty line")
  CALL OK(infile%GetProbe() .EQ. " ", "ReadLine: blank probe")
END BLOCK

! Test 3: a short line
BLOCK
  CALL infile%ReadLine(line)
  CALL OK(line%chars() .EQ. "value = 1", "ReadLine: short line")
  CALL OK(infile%GetProbe() .EQ. "v", "ReadLine: probe of short line")
END BLOCK

! Test 4: a line longer than the buffer
BLOCK
  CALL infile%ReadLine(line)
  CALL OK(LEN(line%chars()) .EQ. 300, "ReadLine: long line length")
  CALL OK(line%chars() .EQ. REPEAT("x", 300), "ReadLine: long line text")
END BLOCK

! Test 5: read after the last line
BLOCK
  CALL OK(.NOT. infile%IsEOF(), "ReadLine: not EOF before")
  CALL infile%ReadLine(line)
  CALL OK(infile%IsEOF(), "ReadLine: EOF after the last line")
  CALL OK(LEN_TRIM(line%chars()) .EQ. 0, "ReadLine: empty at EOF")
END BLOCK

CALL infile%Clear(Delete=math%yes)

CONTAINS

! Writes the input file of the test
SUBROUTINE MakeInput(fname)
  CHARACTER(*), INTENT(IN) :: fname
  INTEGER(I4B) :: iunit

  OPEN (NEWUNIT=iunit, FILE=fname, STATUS="REPLACE", ACTION="WRITE")
  WRITE (iunit, "(A)") "# comment"
  WRITE (iunit, "(A)") ""
  WRITE (iunit, "(A)") "value = 1"
  WRITE (iunit, "(A)") REPEAT("x", 300)
  CLOSE (iunit)
END SUBROUTINE MakeInput

END PROGRAM main
