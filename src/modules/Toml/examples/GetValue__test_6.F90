!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: Read a txt vector with several values per line
!
! A txt file for a vector may hold several values on one line. The
! values are separated by spaces. GetValue_ reads all values of all
! valid lines, in order. Lines that start with `#` are comments.
!
! This test reads `ivecTxt` of GetValue__test_6.toml. The file has the
! lines `1 2 3` and `4 5`. The tests check that:
!
! - GetValue_ gives tsize 5 and the values 1 to 5,
! - GetValue, which allocates the vector, gives the same values.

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

CHARACTER(*), PARAMETER :: tomlFileName = "GetValue__test_6.toml"
TYPE(toml_table), ALLOCATABLE :: table
INTEGER(I4B) :: ivec(10), tsize
LOGICAL(LGT) :: isFound

CALL e%SetQuietMode(math%yes)
CALL GetValue(table=table, filename=tomlFileName)

! Test 1: GetValue_ keeps every value of every line
BLOCK
  LOGICAL(LGT) :: isok
  CALL GetValue_(table=table, key="ivecTxt", VALUE=ivec, tsize=tsize, &
                 isFound=isFound)
  isok = isFound .AND. (tsize .EQ. 5)
  IF (isok) isok = ALL(ivec(1:5) .EQ. [1, 2, 3, 4, 5])
  CALL OK(isok, "Int32: txt with several values per line")
END BLOCK

! Test 2: GetValue gives the same vector
BLOCK
  INTEGER(I4B), ALLOCATABLE :: avec(:)
  LOGICAL(LGT) :: isok
  CALL GetValue(table=table, key="ivecTxt", VALUE=avec, isFound=isFound)
  isok = isFound .AND. ALLOCATED(avec)
  IF (isok) isok = SIZE(avec) .EQ. tsize
  IF (isok) isok = ALL(avec .EQ. ivec(1:tsize))
  CALL OK(isok, "Int32: GetValue and GetValue_ agree")
END BLOCK

DEALLOCATE (table)

END PROGRAM main
