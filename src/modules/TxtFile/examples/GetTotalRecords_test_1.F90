!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Count the records of a text file
!
! `TxtFile_data_1.txt` has 6 lines: 2 comment lines, 1 blank line
! and 3 data lines. GetTotalRecords counts the valid records (see
! IsValidRecord). It reads the whole file and rewinds it, so it can
! be called before reading.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE TxtFile_Class, ONLY: TxtFile_
IMPLICIT NONE

TYPE(TxtFile_) :: obj

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(filename="./TxtFile_data_1.txt", status="OLD", &
                  action="READ")
CALL obj%OPEN()

! Test 1: count all lines
BLOCK
  INTEGER(I4B) :: ans
  ans = obj%GetTotalRecords()
  CALL OK(ans .EQ. 6, "GetTotalRecords: all lines")
END BLOCK

! Test 2: skip comment lines
BLOCK
  INTEGER(I4B) :: ans
  ans = obj%GetTotalRecords(ignoreComment=math%yes)
  CALL OK(ans .EQ. 4, "GetTotalRecords: ignoreComment")
END BLOCK

! Test 3: skip blank lines
BLOCK
  INTEGER(I4B) :: ans
  ans = obj%GetTotalRecords(ignoreBlank=math%yes)
  CALL OK(ans .EQ. 5, "GetTotalRecords: ignoreBlank")
END BLOCK

! Test 4: skip comment and blank lines
BLOCK
  INTEGER(I4B) :: ans
  ans = obj%GetTotalRecords(ignoreComment=math%yes, &
                            ignoreBlank=math%yes, commentSymbol="#")
  CALL OK(ans .EQ. 3, "GetTotalRecords: ignoreComment and ignoreBlank")
END BLOCK

CALL obj%DEALLOCATE()

! Test 5: a file that is not open has zero records
BLOCK
  INTEGER(I4B) :: ans
  CALL obj%Initiate(filename="./TxtFile_data_1.txt", status="OLD", &
                    action="READ")
  ans = obj%GetTotalRecords()
  CALL OK(ans .EQ. 0, "GetTotalRecords: file not open")
  CALL obj%DEALLOCATE()
END BLOCK

END PROGRAM main
