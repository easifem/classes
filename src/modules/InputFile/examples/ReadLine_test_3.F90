!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: ReadLine removes trailing blanks of a long line
!
! ReadLine reads a line in chunks of 256 characters. The test writes a
! line with one letter and 299 blanks, and a line with 300 blanks. Here
! the blanks fill more than one chunk.
!
! The tests check that:
!
! - the line with one letter has length 1,
! - the blank line is empty and gives a blank probe.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE InputFile_Class, ONLY: InputFile_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "ReadLine_test_3.txt"
TYPE(InputFile_) :: infile
TYPE(String) :: line

CALL e%SetQuietMode(math%yes)

CALL MakeInput(filename)
CALL infile%Initiate(filename=filename)
CALL infile%OPEN()

! Test 1: one letter and 299 blanks
BLOCK
  CALL infile%ReadLine(line)
  CALL OK(LEN(line%chars()) .EQ. 1, "trailing blanks: length")
  CALL OK(line%chars() .EQ. "x", "trailing blanks: text")
  CALL OK(infile%GetProbe() .EQ. "x", "trailing blanks: probe")
END BLOCK

! Test 2: 300 blanks
BLOCK
  CALL infile%ReadLine(line)
  CALL OK(LEN(line%chars()) .EQ. 0, "blank line: length")
  CALL OK(infile%GetProbe() .EQ. " ", "blank line: probe")
END BLOCK

CALL infile%Clear(Delete=math%yes)

CONTAINS

! Writes the input file of the test
SUBROUTINE MakeInput(fname)
  CHARACTER(*), INTENT(IN) :: fname
  INTEGER(I4B) :: iunit

  OPEN (NEWUNIT=iunit, FILE=fname, STATUS="REPLACE", ACTION="WRITE")
  WRITE (iunit, "(A)") "x"//REPEAT(" ", 299)
  WRITE (iunit, "(A)") REPEAT(" ", 300)
  CLOSE (iunit)
END SUBROUTINE MakeInput

END PROGRAM main
