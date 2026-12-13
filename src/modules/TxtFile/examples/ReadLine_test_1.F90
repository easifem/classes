!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Read a text file line by line
!
! ReadLine reads the next line of the file into a String, without
! skipping comment or blank lines. Read with a CHARACTER argument
! does the same into a character variable. After the last line,
! ReadLine sets the end-of-file flag, which IsEOF returns.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
USE TxtFile_Class, ONLY: TxtFile_
IMPLICIT NONE

TYPE(TxtFile_) :: obj

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(filename="./TxtFile_data_1.txt", status="OLD", &
                  action="READ")
CALL obj%OPEN()

! Test 1: ReadLine reads the first two lines
BLOCK
  TYPE(String) :: aline
  INTEGER(I4B) :: iostat

  CALL obj%ReadLine(val=aline, iostat=iostat)
  CALL OK(aline%chars() .EQ. &
          "# integer data with comments and a blank line", &
          "ReadLine: comment line is read")

  CALL obj%ReadLine(val=aline, iostat=iostat)
  CALL OK(aline%chars() .EQ. "1 2 3", "ReadLine: data line")
END BLOCK

! Test 2: ReadLine reads a blank line as an empty string
BLOCK
  TYPE(String) :: aline

  CALL obj%ReadLine(val=aline)
  CALL OK(aline%LEN_TRIM() .EQ. 0, "ReadLine: blank line")
END BLOCK

! Test 3: Read into a character variable
BLOCK
  CHARACTER(32) :: achar
  INTEGER(I4B) :: iostat

  CALL obj%READ(val=achar, iostat=iostat)
  CALL OK(TRIM(achar) .EQ. "4 5 6", "Read (CHARACTER): data line")
END BLOCK

! Test 4: read past the last line sets the end-of-file flag
BLOCK
  TYPE(String) :: aline
  INTEGER(I4B) :: ii

  DO ii = 1, 3
    CALL obj%ReadLine(val=aline)
  END DO

  CALL OK(obj%IsEOF(), "ReadLine: IsEOF after the last line")
  CALL OK(aline%LEN_TRIM() .EQ. 0, "ReadLine: empty string at EOF")
END BLOCK

CALL obj%DEALLOCATE()

END PROGRAM main
