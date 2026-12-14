!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: Read a CSV file with an empty cell and blank lines
!
! The file `CSVFile_data_3.csv` has a header on line 1, the row
! `1,,3` on line 2, a blank line, the row `4,5,6` and a blank last
! line. Read skips the blank lines. The empty cell stays in its own
! column, so the cell after it is still in column 3.

PROGRAM main
  USE BaseType, ONLY: math => TypeMathOpt
  USE CSVFile_Class, ONLY: CSVFile_
  USE ExceptionHandler_Class, ONLY: e
  USE ExceptionHandler_Class, ONLY: EXCEPTION_DEBUG
  USE ExceptionHandler_Class, ONLY: EXCEPTION_INFORMATION
  USE GlobalData, ONLY: I4B
  USE Test_Method, ONLY: OK

  IMPLICIT NONE

  CHARACTER(*), PARAMETER :: filename = "./CSVFile_data_3.csv"
  TYPE(CSVFile_) :: obj
  INTEGER(I4B) :: ival
  CHARACTER(16) :: cval

  CALL e%SetQuietMode(EXCEPTION_DEBUG, math%yes)
  CALL e%SetQuietMode(EXCEPTION_INFORMATION, math%yes)

  CALL obj%Initiate(filename=filename, action="READ", status="OLD", &
                    comment="#")
  CALL obj%SetHeaderIndx(1)
  CALL obj%OPEN()
  CALL obj%READ()

  ! Test 1: blank lines are not data rows
  BLOCK
    CALL OK(obj%Getnrows() .EQ. 2, "Read: nrows")
    CALL OK(obj%Getncols() .EQ. 3, "Read: ncols")
  END BLOCK

  ! Test 2: the empty cell is stored as an empty string
  BLOCK
    cval = "x"
    CALL obj%GetValue(irow=1, icol=2, val=cval)
    CALL OK(LEN_TRIM(cval) .EQ. 0, "Read: empty cell (1,2)")
  END BLOCK

  ! Test 3: the cells after the empty cell stay in their column
  BLOCK
    CALL obj%GetValue(irow=1, icol=1, val=ival)
    CALL OK(ival .EQ. 1, "Read: cell (1,1)")
    CALL obj%GetValue(irow=1, icol=3, val=ival)
    CALL OK(ival .EQ. 3, "Read: cell (1,3)")
  END BLOCK

  ! Test 4: the row after the blank line
  BLOCK
    CALL obj%GetValue(irow=2, icol=1, val=ival)
    CALL OK(ival .EQ. 4, "Read: cell (2,1)")
    CALL obj%GetValue(irow=2, icol=2, val=ival)
    CALL OK(ival .EQ. 5, "Read: cell (2,2)")
    CALL obj%GetValue(irow=2, icol=3, val=ival)
    CALL OK(ival .EQ. 6, "Read: cell (2,3)")
  END BLOCK

  CALL obj%DEALLOCATE()
END PROGRAM main
