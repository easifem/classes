!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: Read an allocatable matrix from a csv version 1 file
!
! In a csv file of version 1, each csv column is one matrix column.
! Any number of columns is valid.
!
! This test reads `imatCsv1` of GetValue_test_5.toml. The csv file has
! 2 rows and 3 columns. The test checks that GetValue returns the
! 2 x 3 matrix.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK
USE tomlf, ONLY: toml_table
USE TomlUtility, ONLY: GetValue
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFileName = "GetValue_test_5.toml"
TYPE(toml_table), ALLOCATABLE :: table
INTEGER(I4B), ALLOCATABLE :: imat(:, :)
LOGICAL(LGT) :: isFound

CALL e%SetQuietMode(math%yes)
CALL GetValue(table=table, filename=tomlFileName)

! Test 1: csv version 1 with three columns
BLOCK
  LOGICAL(LGT) :: isok
  CALL GetValue(table=table, key="imatCsv1", VALUE=imat, isFound=isFound)
  isok = isFound .AND. ALLOCATED(imat)
  IF (isok) isok = ALL(SHAPE(imat) .EQ. [2, 3])
  IF (isok) isok = ALL(imat .EQ. RESHAPE([1, 4, 2, 5, 3, 6], [2, 3]))
  CALL OK(isok, "Int32: csv version 1, three columns")
END BLOCK

DEALLOCATE (table)

END PROGRAM main
