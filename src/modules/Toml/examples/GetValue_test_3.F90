!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Read allocatable integer and real matrices from a toml table
!
! Reads keys of GetValue_test_3.toml into allocatable matrices of
! INTEGER(I4B) and REAL(DFP). A key can hold a toml array of arrays,
! a scalar, or the name of a txt or csv file.
!
! The tests check that:
!
! - a toml array of rows gives a matrix with the same rows,
! - a scalar gives a 1 x 1 matrix,
! - a txt file gives one matrix row per valid line,
! - csv version 1 gives the csv columns as matrix columns,
! - csv version 2 gives value(row, col) = value,
! - csv version 3 gives value(r1:r2, c1:c2) = value,
! - a missing key gives isFound false.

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

CHARACTER(*), PARAMETER :: tomlFileName = "GetValue_test_3.toml"
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(toml_table), ALLOCATABLE :: table
INTEGER(I4B), ALLOCATABLE :: imat(:, :)
REAL(DFP), ALLOCATABLE :: rmat(:, :)
LOGICAL(LGT) :: isFound

CALL e%SetQuietMode(math%yes)
CALL GetValue(table=table, filename=tomlFileName)

! Test 1: integer toml array of rows
BLOCK
  CALL GetValue(table=table, key="imat", VALUE=imat, isFound=isFound)
  CALL OK(isFound .AND. &
          SameInt(imat, RESHAPE([1, 4, 2, 5, 3, 6], [2, 3])), &
          "Int32: toml array")
END BLOCK

! Test 2: real toml array of rows
BLOCK
  CALL GetValue(table=table, key="rmat", VALUE=rmat, isFound=isFound)
  CALL OK(isFound .AND. SameReal(rmat, &
          RESHAPE([1.5_DFP, 3.5_DFP, 2.5_DFP, 4.5_DFP], [2, 2])), &
          "Real64: toml array")
END BLOCK

! Test 3: a scalar gives a 1 x 1 matrix
BLOCK
  CALL GetValue(table=table, key="iscalar", VALUE=imat, isFound=isFound)
  CALL OK(isFound .AND. SameInt(imat, RESHAPE([7], [1, 1])), &
          "Int32: scalar value")
END BLOCK

! Test 4: txt file, one row per line, comment lines skipped
BLOCK
  CALL GetValue(table=table, key="imatTxt", VALUE=imat, isFound=isFound)
  CALL OK(isFound .AND. &
          SameInt(imat, RESHAPE([1, 4, 2, 5, 3, 6], [2, 3])), &
          "Int32: txt file")
END BLOCK

! Test 5: csv version 1, csv columns are matrix columns
BLOCK
  CALL GetValue(table=table, key="imatCsv1", VALUE=imat, isFound=isFound)
  CALL OK(isFound .AND. &
          SameInt(imat, RESHAPE([1, 2, 3, 4, 5, 6], [3, 2])), &
          "Int32: csv version 1")
END BLOCK

! Test 6: csv version 2, rows are (row, col, value)
BLOCK
  LOGICAL(LGT) :: isok
  CALL GetValue(table=table, key="imatCsv2", VALUE=imat, isFound=isFound)
  isok = isFound .AND. ALLOCATED(imat)
  IF (isok) isok = ALL(SHAPE(imat) .EQ. [2, 3])
  IF (isok) isok = (imat(1, 1) .EQ. 11) .AND. (imat(2, 2) .EQ. 22) &
                   .AND. (imat(1, 3) .EQ. 13)
  CALL OK(isok, "Int32: csv version 2")
END BLOCK

! Test 7: csv version 3, rows are (r1, r2, c1, c2, value)
BLOCK
  CALL GetValue(table=table, key="imatCsv3", VALUE=imat, isFound=isFound)
  CALL OK(isFound .AND. &
          SameInt(imat, RESHAPE([7, 7, 8, 8, 8, 8], [2, 3])), &
          "Int32: csv version 3")
END BLOCK

! Test 8: missing key gives isFound false
BLOCK
  CALL GetValue(table=table, key="missing", VALUE=rmat, isFound=isFound)
  CALL OK(.NOT. isFound, "Real64: missing key")
END BLOCK

DEALLOCATE (table)

CONTAINS

!----------------------------------------------------------------------------
!                                                                    SameInt
!----------------------------------------------------------------------------

! True if a is allocated and equal to b
FUNCTION SameInt(a, b) RESULT(ans)
  INTEGER(I4B), ALLOCATABLE, INTENT(IN) :: a(:, :)
  INTEGER(I4B), INTENT(IN) :: b(:, :)
  LOGICAL(LGT) :: ans

  ans = ALLOCATED(a)
  IF (.NOT. ans) RETURN
  ans = ALL(SHAPE(a) .EQ. SHAPE(b))
  IF (.NOT. ans) RETURN
  ans = ALL(a .EQ. b)
END FUNCTION SameInt

!----------------------------------------------------------------------------
!                                                                   SameReal
!----------------------------------------------------------------------------

! True if a is allocated and equal to b within tol
FUNCTION SameReal(a, b) RESULT(ans)
  REAL(DFP), ALLOCATABLE, INTENT(IN) :: a(:, :)
  REAL(DFP), INTENT(IN) :: b(:, :)
  LOGICAL(LGT) :: ans

  ans = ALLOCATED(a)
  IF (.NOT. ans) RETURN
  ans = ALL(SHAPE(a) .EQ. SHAPE(b))
  IF (.NOT. ans) RETURN
  ans = ALL(ABS(a - b) .LT. tol)
END FUNCTION SameReal

END PROGRAM main
