!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Read allocatable String and logical arrays from a toml table
!
! Reads keys of GetValue_test_4.toml into an allocatable vector and
! matrix of String, and into an allocatable vector of LOGICAL(LGT).
!
! The tests check that:
!
! - a toml array of strings gives a String vector,
! - a string scalar gives a String vector of size one,
! - isScalar is true for a string scalar,
! - a toml array of string rows gives a String matrix,
! - a string scalar gives a 1 x 1 String matrix,
! - a toml array of booleans gives a logical vector,
! - a boolean scalar gives a logical vector of size one,
! - a missing key gives isFound false.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: LGT
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
USE tomlf, ONLY: toml_table
USE TomlUtility, ONLY: GetValue
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFileName = "GetValue_test_4.toml"
TYPE(toml_table), ALLOCATABLE :: table
TYPE(String), ALLOCATABLE :: svec(:), smat(:, :)
LOGICAL(LGT), ALLOCATABLE :: lvec(:)
LOGICAL(LGT) :: isFound, isok

CALL e%SetQuietMode(math%yes)
CALL GetValue(table=table, filename=tomlFileName)

! Test 1: toml array of strings
BLOCK
  CALL GetValue(table=table, key="names", VALUE=svec, isFound=isFound)
  isok = isFound .AND. ALLOCATED(svec)
  IF (isok) isok = SIZE(svec) .EQ. 3
  IF (isok) isok = (svec(1)%chars() .EQ. "a") .AND. &
                   (svec(2)%chars() .EQ. "bb") .AND. &
                   (svec(3)%chars() .EQ. "ccc")
  CALL OK(isok, "String: toml array")
END BLOCK

! Test 2: a string scalar gives a vector of size one
BLOCK
  CALL GetValue(table=table, key="name", VALUE=svec, isFound=isFound)
  isok = isFound .AND. ALLOCATED(svec)
  IF (isok) isok = SIZE(svec) .EQ. 1
  IF (isok) isok = svec(1)%chars() .EQ. "solo"
  CALL OK(isok, "String: scalar value")
END BLOCK

! Test 3: isScalar is true for a string scalar
BLOCK
  LOGICAL(LGT) :: isScalar
  isScalar = .FALSE.
  CALL GetValue(table=table, key="name", VALUE=svec, isScalar=isScalar)
  CALL OK(isScalar, "String: isScalar")
END BLOCK

! Test 4: toml array of string rows gives a String matrix
BLOCK
  CALL GetValue(table=table, key="grid", VALUE=smat, isFound=isFound)
  isok = isFound .AND. ALLOCATED(smat)
  IF (isok) isok = ALL(SHAPE(smat) .EQ. [2, 3])
  IF (isok) isok = (smat(1, 1)%chars() .EQ. "a") .AND. &
                   (smat(1, 3)%chars() .EQ. "c") .AND. &
                   (smat(2, 1)%chars() .EQ. "d") .AND. &
                   (smat(2, 3)%chars() .EQ. "f")
  CALL OK(isok, "String: toml matrix")
END BLOCK

! Test 5: a string scalar gives a 1 x 1 String matrix
BLOCK
  CALL GetValue(table=table, key="name", VALUE=smat, isFound=isFound)
  isok = isFound .AND. ALLOCATED(smat)
  IF (isok) isok = ALL(SHAPE(smat) .EQ. [1, 1])
  IF (isok) isok = smat(1, 1)%chars() .EQ. "solo"
  CALL OK(isok, "String: scalar matrix")
END BLOCK

! Test 6: toml array of booleans
BLOCK
  CALL GetValue(table=table, key="flags", VALUE=lvec, isFound=isFound)
  isok = isFound .AND. ALLOCATED(lvec)
  IF (isok) isok = SIZE(lvec) .EQ. 3
  IF (isok) isok = lvec(1) .AND. (.NOT. lvec(2)) .AND. lvec(3)
  CALL OK(isok, "Bool: toml array")
END BLOCK

! Test 7: a boolean scalar gives a vector of size one
BLOCK
  CALL GetValue(table=table, key="flag", VALUE=lvec, isFound=isFound)
  isok = isFound .AND. ALLOCATED(lvec)
  IF (isok) isok = SIZE(lvec) .EQ. 1
  IF (isok) isok = .NOT. lvec(1)
  CALL OK(isok, "Bool: scalar value")
END BLOCK

! Test 8: missing keys give isFound false
BLOCK
  LOGICAL(LGT) :: isFound1, isFound2, isFound3
  CALL GetValue(table=table, key="missing", VALUE=svec, isFound=isFound1)
  CALL GetValue(table=table, key="missing", VALUE=smat, isFound=isFound2)
  CALL GetValue(table=table, key="missing", VALUE=lvec, isFound=isFound3)
  CALL OK(.NOT. (isFound1 .OR. isFound2 .OR. isFound3), "missing key")
END BLOCK

DEALLOCATE (table)

END PROGRAM main
