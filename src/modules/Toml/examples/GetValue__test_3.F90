!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Read String and logical arrays into fixed-size arrays
!
! GetValue_ reads into an array that the caller allocates. This test
! reads keys of GetValue_test_4.toml into a String vector of size 5,
! a 5 x 5 String matrix and a logical vector of size 5.
!
! The tests check that:
!
! - a toml array of strings gives tsize and the values,
! - a string scalar gives tsize one and isScalar true,
! - a toml array of string rows gives nrow, ncol and the values,
! - a string scalar gives a 1 x 1 String block,
! - a toml array of booleans gives tsize and the values,
! - a boolean scalar gives tsize one and isScalar true,
! - a missing key gives isFound false.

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

CHARACTER(*), PARAMETER :: tomlFileName = "GetValue_test_4.toml"
TYPE(toml_table), ALLOCATABLE :: table
TYPE(String) :: svec(5), smat(5, 5)
LOGICAL(LGT) :: lvec(5)
INTEGER(I4B) :: tsize, nrow, ncol
LOGICAL(LGT) :: isFound, isScalar, isok

CALL e%SetQuietMode(math%yes)
CALL GetValue(table=table, filename=tomlFileName)

! Test 1: toml array of strings
BLOCK
  CALL GetValue_(table=table, key="names", VALUE=svec, tsize=tsize, &
                 isFound=isFound, isScalar=isScalar)
  isok = isFound .AND. (.NOT. isScalar) .AND. (tsize .EQ. 3)
  IF (isok) isok = (svec(1)%chars() .EQ. "a") .AND. &
                   (svec(2)%chars() .EQ. "bb") .AND. &
                   (svec(3)%chars() .EQ. "ccc")
  CALL OK(isok, "String: toml array")
END BLOCK

! Test 2: a string scalar gives tsize one and isScalar true
BLOCK
  CALL GetValue_(table=table, key="name", VALUE=svec, tsize=tsize, &
                 isFound=isFound, isScalar=isScalar)
  isok = isFound .AND. isScalar .AND. (tsize .EQ. 1)
  IF (isok) isok = svec(1)%chars() .EQ. "solo"
  CALL OK(isok, "String: scalar value")
END BLOCK

! Test 3: toml array of string rows
BLOCK
  CALL GetValue_(table=table, key="grid", VALUE=smat, nrow=nrow, &
                 ncol=ncol, isFound=isFound)
  isok = isFound .AND. (nrow .EQ. 2) .AND. (ncol .EQ. 3)
  IF (isok) isok = (smat(1, 1)%chars() .EQ. "a") .AND. &
                   (smat(1, 3)%chars() .EQ. "c") .AND. &
                   (smat(2, 1)%chars() .EQ. "d") .AND. &
                   (smat(2, 3)%chars() .EQ. "f")
  CALL OK(isok, "String: toml matrix")
END BLOCK

! Test 4: a string scalar gives a 1 x 1 block
BLOCK
  CALL GetValue_(table=table, key="name", VALUE=smat, nrow=nrow, &
                 ncol=ncol, isFound=isFound)
  isok = isFound .AND. (nrow .EQ. 1) .AND. (ncol .EQ. 1)
  IF (isok) isok = smat(1, 1)%chars() .EQ. "solo"
  CALL OK(isok, "String: scalar matrix")
END BLOCK

! Test 5: toml array of booleans
BLOCK
  CALL GetValue_(table=table, key="flags", VALUE=lvec, tsize=tsize, &
                 isFound=isFound)
  isok = isFound .AND. (tsize .EQ. 3)
  IF (isok) isok = lvec(1) .AND. (.NOT. lvec(2)) .AND. lvec(3)
  CALL OK(isok, "Bool: toml array")
END BLOCK

! Test 6: a boolean scalar gives tsize one and isScalar true
BLOCK
  lvec = .TRUE.
  CALL GetValue_(table=table, key="flag", VALUE=lvec, tsize=tsize, &
                 isFound=isFound, isScalar=isScalar)
  CALL OK(isFound .AND. isScalar .AND. (tsize .EQ. 1) .AND. &
          (.NOT. lvec(1)), "Bool: scalar value")
END BLOCK

! Test 7: missing keys give isFound false
BLOCK
  LOGICAL(LGT) :: isFound1, isFound2, isFound3
  CALL GetValue_(table=table, key="missing", VALUE=svec, tsize=tsize, &
                 isFound=isFound1)
  CALL GetValue_(table=table, key="missing", VALUE=smat, nrow=nrow, &
                 ncol=ncol, isFound=isFound2)
  CALL GetValue_(table=table, key="missing", VALUE=lvec, tsize=tsize, &
                 isFound=isFound3)
  CALL OK(.NOT. (isFound1 .OR. isFound2 .OR. isFound3), "missing key")
END BLOCK

DEALLOCATE (table)

END PROGRAM main
