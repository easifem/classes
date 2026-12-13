!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Read a CSV file with a comment line and a header row
!
! The file `CSVFile_data_2.csv` has a comment on line 1, a header on
! line 2 and 3 data rows on lines 3 to 5. SetHeaderIndx takes the
! line number of the header in the file, comment lines included.
! The header row is not counted in Getnrows.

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
  CHARACTER(16) :: cval

  CALL e%SetQuietMode(EXCEPTION_DEBUG, math%yes)
  CALL e%SetQuietMode(EXCEPTION_INFORMATION, math%yes)

  CALL obj%Initiate(filename=filename, action="READ", status="OLD", &
                    comment="#")
  CALL obj%SetHeaderIndx(2)
  CALL obj%OPEN()
  CALL obj%READ()

  ! Test 1: the header and the comment are not data rows
  BLOCK
    CALL OK(obj%Getnrows() .EQ. 3, "SetHeaderIndx: nrows")
    CALL OK(obj%Getncols() .EQ. 4, "SetHeaderIndx: ncols")
  END BLOCK

  ! Test 2: the first data row is the line after the header
  BLOCK
    CALL obj%GetValue(irow=1, icol=1, val=ival)
    CALL OK(ival .EQ. 1, "SetHeaderIndx: cell (1,1)")
    CALL obj%GetValue(irow=3, icol=4, val=cval)
    CALL OK(TRIM(cval) .EQ. "gamma", "SetHeaderIndx: cell (3,4)")
  END BLOCK

  CALL obj%DEALLOCATE()
END PROGRAM main
