!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: Get the header row of a CSV file
!
! The file `CSVFile_data_2.csv` has the header `id,x,flag,name` on
! line 2. GetHeader returns all names, or the name of one column.
! The file `CSVFile_data_1.csv` has no header, so GetHeader returns
! no names and an empty name.

PROGRAM main
  USE BaseType, ONLY: math => TypeMathOpt
  USE CSVFile_Class, ONLY: CSVFile_
  USE ExceptionHandler_Class, ONLY: e
  USE ExceptionHandler_Class, ONLY: EXCEPTION_DEBUG
  USE ExceptionHandler_Class, ONLY: EXCEPTION_INFORMATION
  USE String_Class, ONLY: String
  USE Test_Method, ONLY: OK

  IMPLICIT NONE

  TYPE(CSVFile_) :: obj, obj2
  TYPE(String), ALLOCATABLE :: names(:)
  TYPE(String) :: aname

  CALL e%SetQuietMode(EXCEPTION_DEBUG, math%yes)
  CALL e%SetQuietMode(EXCEPTION_INFORMATION, math%yes)

  CALL obj%Initiate(filename="./CSVFile_data_2.csv", action="READ", &
                    status="OLD", comment="#")
  CALL obj%SetHeaderIndx(2)
  CALL obj%OPEN()
  CALL obj%READ()

  ! Test 1: all names of the header row
  BLOCK
    CALL obj%GetHeader(val=names)
    CALL OK(SIZE(names) .EQ. 4, "GetHeader: size")
    CALL OK(names(1)%chars() .EQ. "id", "GetHeader: name 1")
    CALL OK(names(4)%chars() .EQ. "name", "GetHeader: name 4")
  END BLOCK

  ! Test 2: the name of one column
  BLOCK
    CALL obj%GetHeader(icol=3, val=aname)
    CALL OK(aname%chars() .EQ. "flag", "GetHeader: column 3")
  END BLOCK

  CALL obj%DEALLOCATE()

  CALL obj2%Initiate(filename="./CSVFile_data_1.csv", action="READ", &
                     status="OLD", comment="#")
  CALL obj2%OPEN()
  CALL obj2%READ()

  ! Test 3: a file without a header
  BLOCK
    CALL obj2%GetHeader(val=names)
    CALL OK(SIZE(names) .EQ. 0, "GetHeader: no header, size")
    CALL obj2%GetHeader(icol=1, val=aname)
    CALL OK(LEN_TRIM(aname%chars()) .EQ. 0, "GetHeader: no header, name")
  END BLOCK

  CALL obj2%DEALLOCATE()
END PROGRAM main
