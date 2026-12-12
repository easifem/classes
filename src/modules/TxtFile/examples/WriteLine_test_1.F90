!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Write lines of text to a TxtFile
!
! WriteLine writes a String as one line. Write with a CHARACTER
! argument does the same for a character string. WriteLines writes
! an array of String, one line each. WriteBlank, and its alias
! nextRow, write an empty line, or end a line started with
! advance="NO". The file must be open with write access.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
USE TxtFile_Class, ONLY: TxtFile_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "./WriteLine_test_1_out.txt"
TYPE(TxtFile_) :: outfile, infile
TYPE(String), ALLOCATABLE :: lines(:)

CALL e%SetQuietMode(math%yes)

CALL outfile%Initiate(filename=fname, status="REPLACE", action="WRITE")
CALL outfile%OPEN()

! Write the file
BLOCK
  TYPE(String) :: aline, alines(2)
  INTEGER(I4B) :: iostat

  aline = "first line"
  CALL outfile%WriteLine(val=aline, iostat=iostat)
  CALL OK(iostat .EQ. 0, "WriteLine: iostat is zero")

  CALL outfile%WRITE(val="second line")
  CALL outfile%WriteBlank()

  alines(1) = "a"
  alines(2) = "b"
  CALL outfile%WriteLines(val=alines)

  ! advance="NO" keeps the line open; nextRow ends it
  CALL outfile%WRITE(val="x", advance="NO")
  CALL outfile%WRITE(val="y", advance="NO")
  CALL outfile%nextRow()
END BLOCK

CALL outfile%DEALLOCATE()

CALL infile%Initiate(filename=fname, status="OLD", action="READ")
CALL infile%OPEN()
CALL infile%ReadLines(val=lines)

! Test 1: number of lines
BLOCK
  CALL OK(SIZE(lines) .EQ. 6, "Write: 6 lines in the file")
END BLOCK

! Test 2: WriteLine and Write (CHARACTER)
BLOCK
  CALL OK(lines(1)%chars() .EQ. "first line", "WriteLine: line 1")
  CALL OK(lines(2)%chars() .EQ. "second line", &
          "Write (CHARACTER): line 2")
END BLOCK

! Test 3: WriteBlank
BLOCK
  CALL OK(lines(3)%LEN_TRIM() .EQ. 0, "WriteBlank: line 3 is empty")
END BLOCK

! Test 4: WriteLines
BLOCK
  CALL OK(lines(4)%chars() .EQ. "a", "WriteLines: line 4")
  CALL OK(lines(5)%chars() .EQ. "b", "WriteLines: line 5")
END BLOCK

! Test 5: advance="NO" and nextRow; the line starts with "x"
BLOCK
  CALL OK(lines(6)%slice(1, 1) .EQ. "x", &
          "Write (advance='NO'): line 6 starts with x")
END BLOCK

CALL infile%DEALLOCATE(delete=math%yes)

END PROGRAM main
