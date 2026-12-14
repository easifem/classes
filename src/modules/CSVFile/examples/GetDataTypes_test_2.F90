!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: Get the data types of a CSV file with only a header
!
! The file `CSVFile_data_5.csv` has the header `a,b` and no data rows.
! Read stores the header and no data. GetDataTypes has no data row to
! look at, so `dataType` stays unallocated.

PROGRAM main
  USE BaseType, ONLY: math => TypeMathOpt
  USE CSVFile_Class, ONLY: CSVFile_
  USE ExceptionHandler_Class, ONLY: e
  USE ExceptionHandler_Class, ONLY: EXCEPTION_DEBUG
  USE ExceptionHandler_Class, ONLY: EXCEPTION_INFORMATION
  USE GlobalData, ONLY: I4B
  USE Test_Method, ONLY: OK

  IMPLICIT NONE

  CHARACTER(*), PARAMETER :: filename = "./CSVFile_data_5.csv"
  TYPE(CSVFile_) :: obj

  CALL e%SetQuietMode(EXCEPTION_DEBUG, math%yes)
  CALL e%SetQuietMode(EXCEPTION_INFORMATION, math%yes)

  CALL obj%Initiate(filename=filename, action="READ", status="OLD", &
                    comment="#")
  CALL obj%SetHeaderIndx(1)
  CALL obj%OPEN()
  CALL obj%READ()

  ! Test 1: the file has no data rows
  BLOCK
    CALL OK(obj%Getnrows() .EQ. 0, "Read: nrows")
    CALL OK(obj%Getncols() .EQ. 2, "Read: ncols")
  END BLOCK

  ! Test 2: no data row, the result is not allocated
  BLOCK
    INTEGER(I4B), ALLOCATABLE :: dataType(:)
    CALL obj%GetDataTypes(dataType)
    CALL OK(.NOT. ALLOCATED(dataType), "GetDataTypes: no data rows")
  END BLOCK

  CALL obj%DEALLOCATE()
END PROGRAM main
