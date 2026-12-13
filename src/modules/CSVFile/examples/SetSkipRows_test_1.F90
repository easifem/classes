!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Skip some rows while reading a CSV file
!
! The file `CSVFile_data_2.csv` has a comment on line 1, a header on
! line 2 and 3 data rows on lines 3 to 5. SetSkipRows takes line
! numbers in the file, comment lines included. Repeated numbers are
! removed. Here line 4 (`2,2.5,F,beta`) is skipped.

PROGRAM main
  USE BaseType, ONLY: math => TypeMathOpt
  USE CSVFile_Class, ONLY: CSVFile_
  USE ExceptionHandler_Class, ONLY: e
  USE ExceptionHandler_Class, ONLY: EXCEPTION_DEBUG
  USE ExceptionHandler_Class, ONLY: EXCEPTION_INFORMATION
  USE GlobalData, ONLY: I4B
  USE Test_Method, ONLY: OK

  IMPLICIT NONE

  CHARACTER(*), PARAMETER :: filename = "./CSVFile_data_2.csv"
  TYPE(CSVFile_) :: obj
  INTEGER(I4B) :: ival

  CALL e%SetQuietMode(EXCEPTION_DEBUG, math%yes)
  CALL e%SetQuietMode(EXCEPTION_INFORMATION, math%yes)

  CALL obj%Initiate(filename=filename, action="READ", status="OLD", &
                    comment="#")
  CALL obj%SetHeaderIndx(2)
  CALL obj%SetSkipRows([4, 4])
  CALL obj%OPEN()
  CALL obj%READ()

  ! Test 1: one data row is skipped
  BLOCK
    CALL OK(obj%Getnrows() .EQ. 2, "SetSkipRows: nrows")
  END BLOCK

  ! Test 2: the stored rows are lines 3 and 5
  BLOCK
    CALL obj%GetValue(irow=1, icol=1, val=ival)
    CALL OK(ival .EQ. 1, "SetSkipRows: row 1")
    CALL obj%GetValue(irow=2, icol=1, val=ival)
    CALL OK(ival .EQ. 3, "SetSkipRows: row 2")
  END BLOCK

  CALL obj%DEALLOCATE()
END PROGRAM main
