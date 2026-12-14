!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: Read a csv version 1 matrix into a fixed-size array
!
! In a csv file of version 1, each csv column is one matrix column.
! Any number of columns is valid.
!
! This test reads `imatCsv1` of GetValue_test_5.toml into a 5 x 5
! INTEGER(I4B) array. The csv file has 2 rows and 3 columns. The test
! checks nrow, ncol and the values.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK
USE tomlf, ONLY: toml_table
USE TomlUtility, ONLY: GetValue
USE TomlUtility, ONLY: GetValue_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFileName = "GetValue_test_5.toml"
TYPE(toml_table), ALLOCATABLE :: table
INTEGER(I4B) :: imat(5, 5), nrow, ncol
LOGICAL(LGT) :: isFound

CALL e%SetQuietMode(math%yes)
CALL GetValue(table=table, filename=tomlFileName)

! Test 1: csv version 1 with three columns
BLOCK
  LOGICAL(LGT) :: isok
  CALL GetValue_(table=table, key="imatCsv1", VALUE=imat, nrow=nrow, &
                 ncol=ncol, isFound=isFound)
  isok = isFound .AND. (nrow .EQ. 2) .AND. (ncol .EQ. 3)
  IF (isok) isok = ALL(imat(1:2, 1:3) .EQ. &
                       RESHAPE([1, 4, 2, 5, 3, 6], [2, 3]))
  CALL OK(isok, "Int32: csv version 1, three columns")
END BLOCK

DEALLOCATE (table)

END PROGRAM main
