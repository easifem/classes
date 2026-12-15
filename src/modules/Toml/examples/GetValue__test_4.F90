!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: Read vectors and matrices from txt files into fixed arrays
!
! When the value of a key is the name of a file that does not end in
! `.csv`, GetValue_ reads it as a txt file. A vector file has one
! value per line. A matrix file has one row per line, with the values
! separated by spaces. Lines that start with `#` are comments.
!
! This test reads:
!
! - `ivecTxt` and `rvecTxt` of GetValue_test_2.toml into INTEGER(I4B)
!   and REAL(DFP) arrays of size 10,
! - `imatTxt` of GetValue_test_3.toml into a 5 x 5 INTEGER(I4B) array.
!
! The tests check the values, tsize, nrow and ncol. In Debug builds
! the readers used to stop the program at the first txt line.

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

CHARACTER(*), PARAMETER :: vecFileName = "GetValue_test_2.toml"
CHARACTER(*), PARAMETER :: matFileName = "GetValue_test_3.toml"
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(toml_table), ALLOCATABLE :: vecTable, matTable
LOGICAL(LGT) :: isFound

CALL e%SetQuietMode(math%yes)
CALL GetValue(table=vecTable, filename=vecFileName)
CALL GetValue(table=matTable, filename=matFileName)

! Test 1: integer vector from a txt file
BLOCK
  INTEGER(I4B) :: ivec(10), tsize
  LOGICAL(LGT) :: isok
  CALL GetValue_(table=vecTable, key="ivecTxt", VALUE=ivec, &
                 tsize=tsize, isFound=isFound)
  isok = isFound .AND. (tsize .EQ. 3)
  IF (isok) isok = ALL(ivec(1:3) .EQ. [10, 20, 30])
  CALL OK(isok, "Int32 vector txt")
END BLOCK

! Test 2: real vector from a txt file
BLOCK
  REAL(DFP) :: rvec(10)
  INTEGER(I4B) :: tsize
  LOGICAL(LGT) :: isok
  CALL GetValue_(table=vecTable, key="rvecTxt", VALUE=rvec, &
                 tsize=tsize, isFound=isFound)
  isok = isFound .AND. (tsize .EQ. 2)
  IF (isok) isok = ALL(ABS(rvec(1:2) - [0.5_DFP, 1.5_DFP]) .LT. tol)
  CALL OK(isok, "Real64 vector txt")
END BLOCK

! Test 3: integer matrix from a txt file
BLOCK
  INTEGER(I4B) :: imat(5, 5), nrow, ncol
  LOGICAL(LGT) :: isok
  CALL GetValue_(table=matTable, key="imatTxt", VALUE=imat, &
                 nrow=nrow, ncol=ncol, isFound=isFound)
  isok = isFound .AND. (nrow .EQ. 2) .AND. (ncol .EQ. 3)
  IF (isok) isok = ALL(imat(1:2, 1:3) .EQ. &
                       RESHAPE([1, 4, 2, 5, 3, 6], [2, 3]))
  CALL OK(isok, "Int32 matrix txt")
END BLOCK

DEALLOCATE (vecTable)
DEALLOCATE (matTable)

END PROGRAM main
