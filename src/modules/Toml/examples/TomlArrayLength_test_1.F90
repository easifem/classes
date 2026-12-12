!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Get the number of items in a toml array
!
! TomlArrayLength returns the number of items in the toml array of a
! key. This test uses GetValue_test_2.toml.
!
! The tests check that:
!
! - an array of three items gives 3,
! - an empty array gives 0,
! - a key with a scalar value gives 0,
! - a missing key gives 0.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE tomlf, ONLY: toml_table
USE TomlUtility, ONLY: GetValue
USE TomlUtility, ONLY: TomlArrayLength
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFileName = "GetValue_test_2.toml"
TYPE(toml_table), ALLOCATABLE :: table
INTEGER(I4B) :: ans

CALL e%SetQuietMode(math%yes)
CALL GetValue(table=table, filename=tomlFileName)

! Test 1: an array of three items
BLOCK
  ans = TomlArrayLength(table=table, key="ivec")
  CALL OK(ans .EQ. 3, "array of three items")
END BLOCK

! Test 2: an empty array
BLOCK
  ans = TomlArrayLength(table=table, key="empty")
  CALL OK(ans .EQ. 0, "empty array")
END BLOCK

! Test 3: a key with a scalar value
BLOCK
  ans = TomlArrayLength(table=table, key="iscalar")
  CALL OK(ans .EQ. 0, "scalar value")
END BLOCK

! Test 4: a missing key
BLOCK
  ans = TomlArrayLength(table=table, key="missing")
  CALL OK(ans .EQ. 0, "missing key")
END BLOCK

DEALLOCATE (table)

END PROGRAM main
