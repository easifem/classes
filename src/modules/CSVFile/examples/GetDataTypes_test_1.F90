!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Get the data type of each column of a CSV file
!
! GetDataTypes looks at the first data row and returns one of
! `csv_type_integer`, `csv_type_real`, `csv_type_logical` or
! `csv_type_string` for each column. The first data row of
! `CSVFile_data_2.csv` is `1,1.5,T,alpha`.

PROGRAM main
  USE BaseType, ONLY: math => TypeMathOpt
  USE CSVFile_Class, ONLY: CSVFile_
  USE CSVFile_Class, ONLY: csv_type_integer
  USE CSVFile_Class, ONLY: csv_type_logical
  USE CSVFile_Class, ONLY: csv_type_real
  USE CSVFile_Class, ONLY: csv_type_string
  USE ExceptionHandler_Class, ONLY: e
  USE ExceptionHandler_Class, ONLY: EXCEPTION_DEBUG
  USE ExceptionHandler_Class, ONLY: EXCEPTION_INFORMATION
  USE GlobalData, ONLY: I4B
  USE Test_Method, ONLY: OK

  IMPLICIT NONE

  CHARACTER(*), PARAMETER :: filename = "./CSVFile_data_2.csv"
  TYPE(CSVFile_) :: obj

  CALL e%SetQuietMode(EXCEPTION_DEBUG, math%yes)
  CALL e%SetQuietMode(EXCEPTION_INFORMATION, math%yes)

  ! Test 1: no data read yet, the result is not allocated
  BLOCK
    INTEGER(I4B), ALLOCATABLE :: dataType(:)
    CALL obj%GetDataTypes(dataType)
    CALL OK(.NOT. ALLOCATED(dataType), "GetDataTypes: before Read")
  END BLOCK

  CALL obj%Initiate(filename=filename, action="READ", status="OLD", &
                    comment="#")
  CALL obj%SetHeaderIndx(2)
  CALL obj%OPEN()
  CALL obj%READ()

  ! Test 2: one type per column
  BLOCK
    INTEGER(I4B), ALLOCATABLE :: dataType(:)
    CALL obj%GetDataTypes(dataType)
    CALL OK(SIZE(dataType) .EQ. 4, "GetDataTypes: size")
    CALL OK(dataType(1) .EQ. csv_type_integer, "GetDataTypes: integer")
    CALL OK(dataType(2) .EQ. csv_type_real, "GetDataTypes: real")
    CALL OK(dataType(3) .EQ. csv_type_logical, "GetDataTypes: logical")
    CALL OK(dataType(4) .EQ. csv_type_string, "GetDataTypes: string")
  END BLOCK

  CALL obj%DEALLOCATE()
END PROGRAM main
