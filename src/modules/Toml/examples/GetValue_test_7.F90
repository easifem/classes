!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: An empty toml array is found and gives an empty matrix
!
! The key `m = []` holds an empty toml array. GetValue reports it as
! found, as it does for vectors.
!
! The tests check that:
!
! - an allocatable INTEGER(I4B) matrix becomes 0 x 0,
! - an allocatable String matrix becomes 0 x 0,
! - GetValue_ into a fixed-size INTEGER(I4B) array gives nrow = ncol = 0,
! - GetValue_ into a fixed-size String array gives nrow = ncol = 0.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
USE tomlf, ONLY: toml_table
USE TomlUtility, ONLY: GetValue
USE TomlUtility, ONLY: GetValue_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFileName = "GetValue_test_7.toml"
TYPE(toml_table), ALLOCATABLE :: table
LOGICAL(LGT) :: isFound, isok

CALL e%SetQuietMode(math%yes)
CALL GetValue(table=table, filename=tomlFileName)

! Test 1: allocatable INTEGER(I4B) matrix becomes 0 x 0
BLOCK
  INTEGER(I4B), ALLOCATABLE :: imat(:, :)
  ALLOCATE (imat(2, 2))
  imat = 1
  isFound = math%no
  CALL GetValue(table=table, key="m", VALUE=imat, isFound=isFound)
  isok = isFound .AND. ALLOCATED(imat)
  IF (isok) isok = ALL(SHAPE(imat) .EQ. [0, 0])
  CALL OK(isok, "Int32: empty toml array")
END BLOCK

! Test 2: allocatable String matrix becomes 0 x 0
BLOCK
  TYPE(String), ALLOCATABLE :: smat(:, :)
  ALLOCATE (smat(2, 2))
  isFound = math%no
  CALL GetValue(table=table, key="m", VALUE=smat, isFound=isFound)
  isok = isFound .AND. ALLOCATED(smat)
  IF (isok) isok = ALL(SHAPE(smat) .EQ. [0, 0])
  CALL OK(isok, "String: empty toml array")
END BLOCK

! Test 3: fixed-size INTEGER(I4B) array gives nrow = ncol = 0
BLOCK
  INTEGER(I4B) :: imat(3, 3), nrow, ncol
  imat = 1
  isFound = math%no
  CALL GetValue_(table=table, key="m", VALUE=imat, nrow=nrow, ncol=ncol, &
                 isFound=isFound)
  isok = isFound .AND. (nrow .EQ. 0) .AND. (ncol .EQ. 0)
  CALL OK(isok, "Int32 static: empty toml array")
END BLOCK

! Test 4: fixed-size String array gives nrow = ncol = 0
BLOCK
  TYPE(String) :: smat(3, 3)
  INTEGER(I4B) :: nrow, ncol
  isFound = math%no
  CALL GetValue_(table=table, key="m", VALUE=smat, nrow=nrow, ncol=ncol, &
                 isFound=isFound)
  isok = isFound .AND. (nrow .EQ. 0) .AND. (ncol .EQ. 0)
  CALL OK(isok, "String static: empty toml array")
END BLOCK

DEALLOCATE (table)

END PROGRAM main
