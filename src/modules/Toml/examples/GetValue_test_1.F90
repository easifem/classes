!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Load a toml table and read scalar values from it
!
! Loads GetValue_test_1.toml into a toml table, once by file name and
! once from an open TxtFile_. Then it reads scalar values of type
! INTEGER(I4B), REAL(DFP), String and LOGICAL(LGT).
!
! The tests check that:
!
! - both ways of loading give a table with the key `n`,
! - a key that exists gives its value, isFound true and stat success,
! - a missing key gives default_value, isFound false and stat
!   missing_key,
! - a key of another type gives default_value and isFound false,
! - an integer key can be read as a real,
! - an integer too large for INTEGER(I4B) gives default_value.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
USE tomlf, ONLY: toml_stat
USE tomlf, ONLY: toml_table
USE TomlUtility, ONLY: GetValue
USE TxtFile_Class, ONLY: TxtFile_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFileName = "GetValue_test_1.toml"
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(toml_table), ALLOCATABLE :: table
INTEGER(I4B) :: ival, stat
REAL(DFP) :: rval
LOGICAL(LGT) :: isFound

CALL e%SetQuietMode(math%yes)

! Test 1: load the table by file name
BLOCK
  CALL GetValue(table=table, filename=tomlFileName)
  ival = 0
  IF (ALLOCATED(table)) THEN
    CALL GetValue(table=table, key="n", VALUE=ival, default_value=0_I4B)
  END IF
  CALL OK(ALLOCATED(table) .AND. (ival .EQ. 5), "load by filename")
END BLOCK

! Test 2: load the table from an open TxtFile_
BLOCK
  TYPE(toml_table), ALLOCATABLE :: table2
  TYPE(TxtFile_) :: afile
  CALL afile%Initiate(filename=tomlFileName, action="READ", status="OLD")
  CALL afile%OPEN()
  CALL GetValue(table=table2, afile=afile)
  CALL afile%DEALLOCATE()
  ival = 0
  IF (ALLOCATED(table2)) THEN
    CALL GetValue(table=table2, key="n", VALUE=ival, default_value=0_I4B)
  END IF
  CALL OK(ALLOCATED(table2) .AND. (ival .EQ. 5), "load by afile")
  IF (ALLOCATED(table2)) DEALLOCATE (table2)
END BLOCK

! Test 3: integer key that exists
BLOCK
  CALL GetValue(table=table, key="n", VALUE=ival, default_value=-1_I4B, &
                stat=stat, isFound=isFound)
  CALL OK((ival .EQ. 5) .AND. isFound .AND. &
          (stat .EQ. toml_stat%success), "Int32: found")
END BLOCK

! Test 4: missing integer key gives default_value
BLOCK
  CALL GetValue(table=table, key="m", VALUE=ival, default_value=-1_I4B, &
                stat=stat, isFound=isFound)
  CALL OK((ival .EQ. -1) .AND. (.NOT. isFound) .AND. &
          (stat .EQ. toml_stat%missing_key), "Int32: missing key")
END BLOCK

! Test 5: a string key read as integer gives default_value
BLOCK
  CALL GetValue(table=table, key="name", VALUE=ival, &
                default_value=-1_I4B, stat=stat, isFound=isFound)
  CALL OK((ival .EQ. -1) .AND. (.NOT. isFound) .AND. &
          (stat .EQ. toml_stat%type_mismatch), "Int32: type mismatch")
END BLOCK

! Test 6: integer larger than HUGE(1_I4B) gives default_value
BLOCK
  CALL GetValue(table=table, key="big", VALUE=ival, &
                default_value=-1_I4B, stat=stat, isFound=isFound)
  CALL OK((ival .EQ. -1) .AND. (.NOT. isFound) .AND. &
          (stat .EQ. toml_stat%conversion_error), "Int32: overflow")
END BLOCK

! Test 7: real key, and an integer key read as real
BLOCK
  LOGICAL(LGT) :: isFound2
  CALL GetValue(table=table, key="x", VALUE=rval, &
                default_value=0.0_DFP, isFound=isFound)
  CALL OK(isFound .AND. (ABS(rval - 2.5_DFP) .LT. tol), "Real64: found")
  CALL GetValue(table=table, key="y", VALUE=rval, &
                default_value=0.0_DFP, isFound=isFound2)
  CALL OK(isFound2 .AND. (ABS(rval - 3.0_DFP) .LT. tol), &
          "Real64: integer key")
END BLOCK

! Test 8: missing real key gives default_value
BLOCK
  CALL GetValue(table=table, key="z", VALUE=rval, &
                default_value=-1.0_DFP, isFound=isFound)
  CALL OK((.NOT. isFound) .AND. (ABS(rval + 1.0_DFP) .LT. tol), &
          "Real64: missing key")
END BLOCK

! Test 9: string key, and a missing string key
BLOCK
  TYPE(String) :: sval
  LOGICAL(LGT) :: isFound2
  CALL GetValue(table=table, key="name", VALUE=sval, &
                default_value="none", isFound=isFound)
  CALL OK(isFound .AND. (sval%chars() .EQ. "easifem"), "String: found")
  CALL GetValue(table=table, key="title", VALUE=sval, &
                default_value="none", isFound=isFound2)
  CALL OK((.NOT. isFound2) .AND. (sval%chars() .EQ. "none"), &
          "String: missing key")
END BLOCK

! Test 10: logical key, and a missing logical key
BLOCK
  LOGICAL(LGT) :: lval, isFound2
  lval = .FALSE.
  CALL GetValue(table=table, key="flag", VALUE=lval, &
                default_value=.FALSE., isFound=isFound)
  CALL OK(isFound .AND. lval, "Bool: found")
  CALL GetValue(table=table, key="other", VALUE=lval, &
                default_value=.TRUE., isFound=isFound2)
  CALL OK((.NOT. isFound2) .AND. lval, "Bool: missing key")
END BLOCK

DEALLOCATE (table)

END PROGRAM main
