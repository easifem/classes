!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Get the first character of the last line read
!
! The test writes a file with a comment line, a line that starts with
! a blank and a data line. An InputFile_ reads them one by one.
!
! The tests check that GetProbe returns:
!
! - a blank for a new object,
! - the first character of each line read, including a leading blank.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE InputFile_Class, ONLY: InputFile_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "GetProbe_test_1.txt"
TYPE(InputFile_) :: infile
TYPE(String) :: line

CALL e%SetQuietMode(math%yes)

CALL MakeInput(filename)

! Test 1: default value
BLOCK
  CALL OK(infile%GetProbe() .EQ. " ", "GetProbe: default blank")
END BLOCK

CALL infile%Initiate(filename=filename)
CALL infile%OPEN()

! Test 2: probe of each line
BLOCK
  CALL infile%ReadLine(line)
  CALL OK(infile%GetProbe() .EQ. "!", "GetProbe: comment line")
  CALL infile%ReadLine(line)
  CALL OK(infile%GetProbe() .EQ. " ", "GetProbe: leading blank")
  CALL infile%ReadLine(line)
  CALL OK(infile%GetProbe() .EQ. "1", "GetProbe: data line")
END BLOCK

CALL infile%Clear(Delete=math%yes)

CONTAINS

! Writes the input file of the test
SUBROUTINE MakeInput(fname)
  CHARACTER(*), INTENT(IN) :: fname
  INTEGER(I4B) :: iunit

  OPEN (NEWUNIT=iunit, FILE=fname, STATUS="REPLACE", ACTION="WRITE")
  WRITE (iunit, "(A)") "! comment"
  WRITE (iunit, "(A)") "  indented"
  WRITE (iunit, "(A)") "1.0 2.0"
  CLOSE (iunit)
END SUBROUTINE MakeInput

END PROGRAM main
