!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Read allocatable integer and real vectors from a toml table
!
! Reads keys of GetValue_test_2.toml into allocatable vectors of
! INTEGER(I4B) and REAL(DFP). A key can hold a toml array, a scalar,
! or the name of a txt or csv file.
!
! The tests check that:
!
! - a toml array gives a vector of the same size and values,
! - an empty toml array gives a vector of size zero,
! - a scalar gives a vector of size one, and isScalar true,
! - a txt file gives one value per valid line,
! - csv version 1 gives the first column,
! - csv version 2 gives value(index) = value,
! - csv version 3 gives value(start:end) = value,
! - a missing key gives isFound false and leaves the vector as it was.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK
USE tomlf, ONLY: toml_table
USE TomlUtility, ONLY: GetValue
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFileName = "GetValue_test_2.toml"
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(toml_table), ALLOCATABLE :: table
INTEGER(I4B), ALLOCATABLE :: ivec(:)
REAL(DFP), ALLOCATABLE :: rvec(:)
LOGICAL(LGT) :: isFound

CALL e%SetQuietMode(math%yes)
CALL GetValue(table=table, filename=tomlFileName)

! Test 1: integer toml array
BLOCK
  CALL GetValue(table=table, key="ivec", VALUE=ivec, isFound=isFound)
  CALL OK(isFound .AND. SameInt(ivec, [1, 2, 3]), "Int32: toml array")
END BLOCK

! Test 2: real toml array
BLOCK
  CALL GetValue(table=table, key="rvec", VALUE=rvec, isFound=isFound)
  CALL OK(isFound .AND. SameReal(rvec, [1.5_DFP, 2.5_DFP, 3.5_DFP]), &
          "Real64: toml array")
END BLOCK

! Test 3: empty toml array gives size zero
BLOCK
  CALL GetValue(table=table, key="empty", VALUE=ivec, isFound=isFound)
  CALL OK(isFound .AND. (SIZE(ivec) .EQ. 0), "Int32: empty array")
END BLOCK

! Test 4: a scalar gives a vector of size one
BLOCK
  CALL GetValue(table=table, key="iscalar", VALUE=ivec, isFound=isFound)
  CALL OK(isFound .AND. SameInt(ivec, [7]), "Int32: scalar value")
  CALL GetValue(table=table, key="rscalar", VALUE=rvec, isFound=isFound)
  CALL OK(isFound .AND. SameReal(rvec, [4.5_DFP]), "Real64: scalar value")
END BLOCK

! Test 5: isScalar is true for a scalar and false for an array
BLOCK
  LOGICAL(LGT) :: isScalar1, isScalar2
  isScalar1 = .FALSE.
  isScalar2 = .TRUE.
  CALL GetValue(table=table, key="iscalar", VALUE=ivec, &
                isScalar=isScalar1)
  CALL GetValue(table=table, key="ivec", VALUE=ivec, isScalar=isScalar2)
  CALL OK(isScalar1 .AND. (.NOT. isScalar2), "Int32: isScalar")
END BLOCK

! Test 6: txt file, one value per line, comment lines skipped
BLOCK
  CALL GetValue(table=table, key="ivecTxt", VALUE=ivec, isFound=isFound)
  CALL OK(isFound .AND. SameInt(ivec, [10, 20, 30]), "Int32: txt file")
  CALL GetValue(table=table, key="rvecTxt", VALUE=rvec, isFound=isFound)
  CALL OK(isFound .AND. SameReal(rvec, [0.5_DFP, 1.5_DFP]), &
          "Real64: txt file")
END BLOCK

! Test 7: csv version 1, the first column is the vector
BLOCK
  CALL GetValue(table=table, key="ivecCsv1", VALUE=ivec, isFound=isFound)
  CALL OK(isFound .AND. SameInt(ivec, [4, 5, 6]), "Int32: csv version 1")
END BLOCK

! Test 8: csv version 2, rows are (index, value)
BLOCK
  LOGICAL(LGT) :: isok
  CALL GetValue(table=table, key="ivecCsv2", VALUE=ivec, isFound=isFound)
  isok = isFound .AND. (SIZE(ivec) .EQ. 3)
  IF (isok) isok = (ivec(1) .EQ. 11) .AND. (ivec(3) .EQ. 33)
  CALL OK(isok, "Int32: csv version 2")
END BLOCK

! Test 9: csv version 3, rows are (start, end, value)
BLOCK
  CALL GetValue(table=table, key="ivecCsv3", VALUE=ivec, isFound=isFound)
  CALL OK(isFound .AND. SameInt(ivec, [5, 5, 9, 9]), &
          "Int32: csv version 3")
  CALL GetValue(table=table, key="rvecCsv3", VALUE=rvec, isFound=isFound)
  CALL OK(isFound .AND. SameReal(rvec, [1.5_DFP, 1.5_DFP, 1.5_DFP]), &
          "Real64: csv version 3")
END BLOCK

! Test 10: missing key leaves the vector as it was
BLOCK
  ivec = [-1, -2]
  CALL GetValue(table=table, key="missing", VALUE=ivec, isFound=isFound)
  CALL OK((.NOT. isFound) .AND. SameInt(ivec, [-1, -2]), &
          "Int32: missing key")
END BLOCK

DEALLOCATE (table)

CONTAINS

!----------------------------------------------------------------------------
!                                                                    SameInt
!----------------------------------------------------------------------------

! True if a is allocated and equal to b
FUNCTION SameInt(a, b) RESULT(ans)
  INTEGER(I4B), ALLOCATABLE, INTENT(IN) :: a(:)
  INTEGER(I4B), INTENT(IN) :: b(:)
  LOGICAL(LGT) :: ans

  ans = ALLOCATED(a)
  IF (.NOT. ans) RETURN
  ans = SIZE(a) .EQ. SIZE(b)
  IF (.NOT. ans) RETURN
  ans = ALL(a .EQ. b)
END FUNCTION SameInt

!----------------------------------------------------------------------------
!                                                                   SameReal
!----------------------------------------------------------------------------

! True if a is allocated and equal to b within tol
FUNCTION SameReal(a, b) RESULT(ans)
  REAL(DFP), ALLOCATABLE, INTENT(IN) :: a(:)
  REAL(DFP), INTENT(IN) :: b(:)
  LOGICAL(LGT) :: ans

  ans = ALLOCATED(a)
  IF (.NOT. ans) RETURN
  ans = SIZE(a) .EQ. SIZE(b)
  IF (.NOT. ans) RETURN
  ans = ALL(ABS(a - b) .LT. tol)
END FUNCTION SameReal

END PROGRAM main
