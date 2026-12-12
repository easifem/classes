!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Read all valid records of a text file at once
!
! ReadLines reads the whole file into an array of String, one
! entry per valid record (see IsValidRecord). It allocates the
! array, so pass an allocatable array.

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

! Test 1: read only the data lines
BLOCK
  TYPE(String), ALLOCATABLE :: lines(:)
  INTEGER(I4B) :: iostat

  CALL obj%ReadLines(val=lines, iostat=iostat, ignoreComment=math%yes, &
                     ignoreBlank=math%yes)

  CALL OK(SIZE(lines) .EQ. 3, "ReadLines: 3 data lines")
  CALL OK(lines(1)%chars() .EQ. "1 2 3", "ReadLines: line 1")
  CALL OK(lines(2)%chars() .EQ. "4 5 6", "ReadLines: line 2")
  CALL OK(lines(3)%chars() .EQ. "7 8", "ReadLines: line 3")
END BLOCK

! Test 2: read all lines with the generic Read
BLOCK
  TYPE(String), ALLOCATABLE :: lines(:)

  CALL obj%REWIND()
  CALL obj%READ(val=lines)

  CALL OK(SIZE(lines) .EQ. 6, "Read (String array): 6 lines")
  CALL OK(lines(3)%LEN_TRIM() .EQ. 0, "Read (String array): blank line")
  CALL OK(lines(6)%chars() .EQ. "7 8", "Read (String array): last line")
END BLOCK

CALL obj%DEALLOCATE()

END PROGRAM main
