!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Read integer and real matrices into fixed-size arrays
!
! GetValue_ reads a matrix into an array that the caller allocates.
! It returns the number of rows and columns read in nrow and ncol.
! The array must be large enough.
!
! This test reads keys of GetValue_test_3.toml into 5 x 5 arrays of
! INTEGER(I4B) and REAL(DFP).
!
! The tests check that:
!
! - a toml array of rows gives nrow, ncol and the values,
! - a scalar gives a 1 x 1 block,
! - csv versions 1, 2 and 3 give the values, nrow and ncol,
! - a missing key gives isFound false, nrow and ncol zero.
!
! The test does not read txt files. In Debug builds GetValue_ stops
! the program at the first txt line it reads.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK
USE tomlf, ONLY: toml_table
USE TomlUtility, ONLY: GetValue
USE TomlUtility, ONLY: GetValue_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFileName = "GetValue_test_3.toml"
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(toml_table), ALLOCATABLE :: table
INTEGER(I4B) :: imat(5, 5), nrow, ncol
REAL(DFP) :: rmat(5, 5)
LOGICAL(LGT) :: isFound

CALL e%SetQuietMode(math%yes)
CALL GetValue(table=table, filename=tomlFileName)

! Test 1: integer toml array of rows
BLOCK
  CALL GetValue_(table=table, key="imat", VALUE=imat, nrow=nrow, &
                 ncol=ncol, isFound=isFound)
  CALL OK(isFound .AND. SameInt(nrow, ncol, &
          RESHAPE([1, 4, 2, 5, 3, 6], [2, 3])), "Int32: toml array")
END BLOCK

! Test 2: real toml array of rows
BLOCK
  LOGICAL(LGT) :: isok
  CALL GetValue_(table=table, key="rmat", VALUE=rmat, nrow=nrow, &
                 ncol=ncol, isFound=isFound)
  isok = isFound .AND. (nrow .EQ. 2) .AND. (ncol .EQ. 2)
  IF (isok) isok = ALL(ABS(rmat(1:2, 1:2) - RESHAPE( &
                   [1.5_DFP, 3.5_DFP, 2.5_DFP, 4.5_DFP], [2, 2])) .LT. tol)
  CALL OK(isok, "Real64: toml array")
END BLOCK

! Test 3: a scalar gives a 1 x 1 block
BLOCK
  CALL GetValue_(table=table, key="iscalar", VALUE=imat, nrow=nrow, &
                 ncol=ncol, isFound=isFound)
  CALL OK(isFound .AND. SameInt(nrow, ncol, RESHAPE([7], [1, 1])), &
          "Int32: scalar value")
END BLOCK

! Test 4: csv version 1, csv columns are matrix columns
BLOCK
  CALL GetValue_(table=table, key="imatCsv1", VALUE=imat, nrow=nrow, &
                 ncol=ncol, isFound=isFound)
  CALL OK(isFound .AND. SameInt(nrow, ncol, &
          RESHAPE([1, 2, 3, 4, 5, 6], [3, 2])), "Int32: csv version 1")
END BLOCK

! Test 5: csv version 2, rows are (row, col, value)
BLOCK
  imat = 0
  CALL GetValue_(table=table, key="imatCsv2", VALUE=imat, nrow=nrow, &
                 ncol=ncol, isFound=isFound)
  CALL OK(isFound .AND. SameInt(nrow, ncol, &
          RESHAPE([11, 0, 0, 22, 13, 0], [2, 3])), "Int32: csv version 2")
END BLOCK

! Test 6: csv version 3, rows are (r1, r2, c1, c2, value)
BLOCK
  CALL GetValue_(table=table, key="imatCsv3", VALUE=imat, nrow=nrow, &
                 ncol=ncol, isFound=isFound)
  CALL OK(isFound .AND. SameInt(nrow, ncol, &
          RESHAPE([7, 7, 8, 8, 8, 8], [2, 3])), "Int32: csv version 3")
END BLOCK

! Test 7: missing key
BLOCK
  CALL GetValue_(table=table, key="missing", VALUE=rmat, nrow=nrow, &
                 ncol=ncol, isFound=isFound)
  CALL OK((.NOT. isFound) .AND. (nrow .EQ. 0) .AND. (ncol .EQ. 0), &
          "Real64: missing key")
END BLOCK

DEALLOCATE (table)

CONTAINS

!----------------------------------------------------------------------------
!                                                                    SameInt
!----------------------------------------------------------------------------

! True if imat(1:nr, 1:nc) equals b
FUNCTION SameInt(nr, nc, b) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: nr, nc
  INTEGER(I4B), INTENT(IN) :: b(:, :)
  LOGICAL(LGT) :: ans

  ans = (nr .EQ. SIZE(b, 1)) .AND. (nc .EQ. SIZE(b, 2))
  IF (.NOT. ans) RETURN
  ans = ALL(imat(1:nr, 1:nc) .EQ. b)
END FUNCTION SameInt

END PROGRAM main
