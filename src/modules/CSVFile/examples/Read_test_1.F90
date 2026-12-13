!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Read a CSV file without a header and get its size
!
! The file `CSVFile_data_1.csv` has 3 rows and 2 integer columns.
! Initiate sets the file name and the comment symbol, Open opens
! the file, and Read stores every cell. Getnrows and Getncols give
! the size of the stored data. Deallocate resets the sizes to zero.

PROGRAM main
  USE BaseType, ONLY: math => TypeMathOpt
  USE CSVFile_Class, ONLY: CSVFile_
  USE ExceptionHandler_Class, ONLY: e
  USE ExceptionHandler_Class, ONLY: EXCEPTION_DEBUG
  USE ExceptionHandler_Class, ONLY: EXCEPTION_INFORMATION
  USE GlobalData, ONLY: I4B
  USE Test_Method, ONLY: OK

  IMPLICIT NONE

  CHARACTER(*), PARAMETER :: filename = "./CSVFile_data_1.csv"
  TYPE(CSVFile_) :: obj
  INTEGER(I4B) :: ival

  CALL e%SetQuietMode(EXCEPTION_DEBUG, math%yes)
  CALL e%SetQuietMode(EXCEPTION_INFORMATION, math%yes)

  CALL obj%Initiate(filename=filename, action="READ", status="OLD", &
                    comment="#")
  CALL obj%OPEN()
  CALL obj%READ()

  ! Test 1: size of the data
  BLOCK
    CALL OK(obj%Getnrows() .EQ. 3, "Read: nrows")
    CALL OK(obj%Getncols() .EQ. 2, "Read: ncols")
  END BLOCK

  ! Test 2: first and last cells
  BLOCK
    CALL obj%GetValue(irow=1, icol=1, val=ival)
    CALL OK(ival .EQ. 1, "Read: cell (1,1)")
    CALL obj%GetValue(irow=3, icol=2, val=ival)
    CALL OK(ival .EQ. 30, "Read: cell (3,2)")
  END BLOCK

  ! Test 3: Deallocate resets the sizes
  BLOCK
    CALL obj%DEALLOCATE()
    CALL OK(obj%Getnrows() .EQ. 0, "Deallocate: nrows")
    CALL OK(obj%Getncols() .EQ. 0, "Deallocate: ncols")
  END BLOCK
END PROGRAM main
