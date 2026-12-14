!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: Skip rows that are not data rows, and use another comment
!
! The file `CSVFile_data_2.csv` has a comment on line 1, a header on
! line 2 and 3 data rows on lines 3 to 5. SetSkipRows names line 1
! (the comment), line 2 (the header) and line 9 (past the end). None
! of them is a data row, so all 3 data rows are read.
!
! The file `CSVFile_data_4.csv` uses `%` as the comment symbol. It has
! 2 data rows and 2 comment lines. Getnrows counts the data rows only.

PROGRAM main
  USE BaseType, ONLY: math => TypeMathOpt
  USE CSVFile_Class, ONLY: CSVFile_
  USE ExceptionHandler_Class, ONLY: e
  USE ExceptionHandler_Class, ONLY: EXCEPTION_DEBUG
  USE ExceptionHandler_Class, ONLY: EXCEPTION_INFORMATION
  USE GlobalData, ONLY: I4B
  USE Test_Method, ONLY: OK

  IMPLICIT NONE

  TYPE(CSVFile_) :: obj, obj2
  INTEGER(I4B) :: ival

  CALL e%SetQuietMode(EXCEPTION_DEBUG, math%yes)
  CALL e%SetQuietMode(EXCEPTION_INFORMATION, math%yes)

  ! Test 1: skipped lines that are not data rows do not change nrows
  BLOCK
    CALL obj%Initiate(filename="./CSVFile_data_2.csv", action="READ", &
                      status="OLD", comment="#")
    CALL obj%SetHeaderIndx(2)
    CALL obj%SetSkipRows([1, 2, 9])
    CALL obj%OPEN()
    CALL obj%READ()

    CALL OK(obj%Getnrows() .EQ. 3, "SetSkipRows: nrows")
    CALL OK(obj%Getncols() .EQ. 4, "SetSkipRows: ncols")
    CALL obj%GetValue(irow=1, icol=1, val=ival)
    CALL OK(ival .EQ. 1, "SetSkipRows: row 1")
    CALL obj%GetValue(irow=3, icol=1, val=ival)
    CALL OK(ival .EQ. 3, "SetSkipRows: row 3")
    CALL obj%DEALLOCATE()
  END BLOCK

  ! Test 2: lines with the comment symbol `%` are not data rows
  BLOCK
    CALL obj2%Initiate(filename="./CSVFile_data_4.csv", action="READ", &
                       status="OLD", comment="%")
    CALL obj2%OPEN()
    CALL obj2%READ()

    CALL OK(obj2%Getnrows() .EQ. 2, "comment %: nrows")
    CALL OK(obj2%Getncols() .EQ. 2, "comment %: ncols")
    CALL obj2%GetValue(irow=2, icol=1, val=ival)
    CALL OK(ival .EQ. 2, "comment %: cell (2,1)")
    CALL obj2%GetValue(irow=2, icol=2, val=ival)
    CALL OK(ival .EQ. 20, "comment %: cell (2,2)")
    CALL obj2%DEALLOCATE()
  END BLOCK
END PROGRAM main
