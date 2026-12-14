!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: A missing key leaves an allocatable matrix unchanged
!
! When GetValue finds no value under the key, it sets isFound to false.
! It does not touch VALUE. An allocated matrix stays allocated and
! keeps its content. This holds for every kind.
!
! This test reads the key `missing`, which GetValue_test_5.toml does
! not have, into allocated INTEGER(INT16) and INTEGER(I4B) matrices.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: INT16
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK
USE tomlf, ONLY: toml_table
USE TomlUtility, ONLY: GetValue
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFileName = "GetValue_test_5.toml"
TYPE(toml_table), ALLOCATABLE :: table
LOGICAL(LGT) :: isFound

CALL e%SetQuietMode(math%yes)
CALL GetValue(table=table, filename=tomlFileName)

! Test 1: INTEGER(INT16) matrix keeps its content
BLOCK
  INTEGER(INT16), ALLOCATABLE :: m16(:, :)
  LOGICAL(LGT) :: isok
  ALLOCATE (m16(2, 2))
  m16 = 1_INT16
  CALL GetValue(table=table, key="missing", VALUE=m16, isFound=isFound)
  isok = (.NOT. isFound) .AND. ALLOCATED(m16)
  IF (isok) isok = ALL(SHAPE(m16) .EQ. [2, 2])
  IF (isok) isok = ALL(m16 .EQ. 1_INT16)
  CALL OK(isok, "Int16: missing key keeps VALUE")
END BLOCK

! Test 2: INTEGER(I4B) matrix keeps its content
BLOCK
  INTEGER(I4B), ALLOCATABLE :: m32(:, :)
  LOGICAL(LGT) :: isok
  ALLOCATE (m32(2, 2))
  m32 = 1
  CALL GetValue(table=table, key="missing", VALUE=m32, isFound=isFound)
  isok = (.NOT. isFound) .AND. ALLOCATED(m32)
  IF (isok) isok = ALL(SHAPE(m32) .EQ. [2, 2])
  IF (isok) isok = ALL(m32 .EQ. 1)
  CALL OK(isok, "Int32: missing key keeps VALUE")
END BLOCK

DEALLOCATE (table)

END PROGRAM main
