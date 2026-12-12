!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Get the number of records and the longest record
!
! GetTotalDataBounds returns two numbers: the number of valid
! records, and the largest number of values in one record. These
! are the row and column counts of the matrix that Read fills.
! `TxtFile_data_1.txt` has 3 data lines with 3, 3 and 2 values.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE TxtFile_Class, ONLY: TxtFile_
IMPLICIT NONE

TYPE(TxtFile_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: 3 records, at most 3 values in a record
BLOCK
  INTEGER(I4B) :: ans(2)

  CALL obj%Initiate(filename="./TxtFile_data_1.txt", status="OLD", &
                    action="READ")
  CALL obj%OPEN()

  ans = obj%GetTotalDataBounds(ignoreComment=math%yes, &
                               ignoreBlank=math%yes)
  CALL OK(ALL(ans .EQ. [3, 3]), "GetTotalDataBounds: [3, 3]")

  CALL obj%DEALLOCATE()
END BLOCK

! Test 2: a file that is not open gives [0, 0]
BLOCK
  INTEGER(I4B) :: ans(2)

  CALL obj%Initiate(filename="./TxtFile_data_2.txt", status="OLD", &
                    action="READ")
  ans = obj%GetTotalDataBounds()
  CALL OK(ALL(ans .EQ. [0, 0]), "GetTotalDataBounds: file not open")

  CALL obj%OPEN()
  ans = obj%GetTotalDataBounds()
  CALL OK(ALL(ans .EQ. [2, 2]), "GetTotalDataBounds: [2, 2]")

  CALL obj%DEALLOCATE()
END BLOCK

END PROGRAM main
