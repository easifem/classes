!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Count the data values in a text file
!
! `TxtFile_data_1.txt` has 3 data lines with 3, 3 and 2 values,
! plus comment and blank lines. GetTotalData splits each valid
! record at the separator (a space by default) and adds up the
! number of values. Skip comment and blank lines when the file
! has them.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE TxtFile_Class, ONLY: TxtFile_
IMPLICIT NONE

TYPE(TxtFile_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: count values with a space separator
BLOCK
  INTEGER(I4B) :: ans

  CALL obj%Initiate(filename="./TxtFile_data_1.txt", status="OLD", &
                    action="READ")
  CALL obj%OPEN()

  ans = obj%GetTotalData(ignoreComment=math%yes, ignoreBlank=math%yes)
  CALL OK(ans .EQ. 8, "GetTotalData: 8 values")

  ! The file is rewound, so a second call gives the same result
  ans = obj%GetTotalData(ignoreComment=math%yes, ignoreBlank=math%yes, &
                         separator=" ")
  CALL OK(ans .EQ. 8, "GetTotalData: second call, separator=' '")

  CALL obj%DEALLOCATE()
END BLOCK

! Test 2: count values in a file with real numbers
BLOCK
  INTEGER(I4B) :: ans

  CALL obj%Initiate(filename="./TxtFile_data_2.txt", status="OLD", &
                    action="READ")
  CALL obj%OPEN()

  ans = obj%GetTotalData()
  CALL OK(ans .EQ. 4, "GetTotalData: 4 real values")

  CALL obj%DEALLOCATE()
END BLOCK

END PROGRAM main
