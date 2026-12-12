!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Read integer and real vectors into fixed-size arrays
!
! GetValue_ reads a vector into an array that the caller allocates.
! It returns the number of values read in tsize. The array must be
! large enough.
!
! This test reads keys of GetValue_test_2.toml into arrays of size 10
! of INTEGER(I4B) and REAL(DFP).
!
! The tests check that:
!
! - a toml array gives tsize and the values,
! - an empty toml array gives tsize zero and isFound true,
! - a scalar gives tsize one and isScalar true,
! - csv versions 1, 2 and 3 give the values and tsize,
! - a missing key gives isFound false and tsize zero.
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

CHARACTER(*), PARAMETER :: tomlFileName = "GetValue_test_2.toml"
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(toml_table), ALLOCATABLE :: table
INTEGER(I4B) :: ivec(10), tsize
REAL(DFP) :: rvec(10)
LOGICAL(LGT) :: isFound, isScalar

CALL e%SetQuietMode(math%yes)
CALL GetValue(table=table, filename=tomlFileName)

! Test 1: integer toml array
BLOCK
  CALL GetValue_(table=table, key="ivec", VALUE=ivec, tsize=tsize, &
                 isFound=isFound, isScalar=isScalar)
  CALL OK(isFound .AND. (.NOT. isScalar) .AND. (tsize .EQ. 3) .AND. &
          ALL(ivec(1:3) .EQ. [1, 2, 3]), "Int32: toml array")
END BLOCK

! Test 2: real toml array
BLOCK
  CALL GetValue_(table=table, key="rvec", VALUE=rvec, tsize=tsize, &
                 isFound=isFound)
  CALL OK(isFound .AND. (tsize .EQ. 3) .AND. &
          ALL(ABS(rvec(1:3) - [1.5_DFP, 2.5_DFP, 3.5_DFP]) .LT. tol), &
          "Real64: toml array")
END BLOCK

! Test 3: empty toml array
BLOCK
  CALL GetValue_(table=table, key="empty", VALUE=ivec, tsize=tsize, &
                 isFound=isFound)
  CALL OK(isFound .AND. (tsize .EQ. 0), "Int32: empty array")
END BLOCK

! Test 4: a scalar gives tsize one and isScalar true
BLOCK
  CALL GetValue_(table=table, key="iscalar", VALUE=ivec, tsize=tsize, &
                 isFound=isFound, isScalar=isScalar)
  CALL OK(isFound .AND. isScalar .AND. (tsize .EQ. 1) .AND. &
          (ivec(1) .EQ. 7), "Int32: scalar value")
END BLOCK

! Test 5: csv version 1
BLOCK
  CALL GetValue_(table=table, key="ivecCsv1", VALUE=ivec, tsize=tsize, &
                 isFound=isFound)
  CALL OK(isFound .AND. (tsize .EQ. 3) .AND. &
          ALL(ivec(1:3) .EQ. [4, 5, 6]), "Int32: csv version 1")
END BLOCK

! Test 6: csv version 2, tsize is the largest index
BLOCK
  ivec = 0
  CALL GetValue_(table=table, key="ivecCsv2", VALUE=ivec, tsize=tsize, &
                 isFound=isFound)
  CALL OK(isFound .AND. (tsize .EQ. 3) .AND. &
          ALL(ivec(1:3) .EQ. [11, 0, 33]), "Int32: csv version 2")
END BLOCK

! Test 7: csv version 3, tsize is the largest end index
BLOCK
  LOGICAL(LGT) :: isFound2
  INTEGER(I4B) :: tsize2
  CALL GetValue_(table=table, key="ivecCsv3", VALUE=ivec, tsize=tsize, &
                 isFound=isFound)
  CALL OK(isFound .AND. (tsize .EQ. 4) .AND. &
          ALL(ivec(1:4) .EQ. [5, 5, 9, 9]), "Int32: csv version 3")
  CALL GetValue_(table=table, key="rvecCsv3", VALUE=rvec, tsize=tsize2, &
                 isFound=isFound2)
  CALL OK(isFound2 .AND. (tsize2 .EQ. 3) .AND. &
          ALL(ABS(rvec(1:3) - 1.5_DFP) .LT. tol), "Real64: csv version 3")
END BLOCK

! Test 8: missing key
BLOCK
  CALL GetValue_(table=table, key="missing", VALUE=ivec, tsize=tsize, &
                 isFound=isFound)
  CALL OK((.NOT. isFound) .AND. (tsize .EQ. 0), "Int32: missing key")
END BLOCK

DEALLOCATE (table)

END PROGRAM main
