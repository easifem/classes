!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: Read the options of a node field from a toml table
!
! AbstractNodeFieldReadOptsFromToml reads the keys name, engine,
! fieldType, spaceCompo and timeCompo of a node field (see
! ReadOptsFromToml_test_1.toml):
!
!- u has all the keys,
!- v has no spaceCompo and no timeCompo: they are 1 and the flags
!  isSpaceCompo, isTimeCompo are false,
!- w has spaceCompo and timeCompo as vectors: the first entry is
!  returned.

PROGRAM main
USE AbstractNodeField_Class, ONLY: AbstractNodeFieldReadOptsFromToml
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FieldOpt_Class, ONLY: TypeFieldOpt
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK
USE tomlf, ONLY: toml_get => get_value
USE tomlf, ONLY: toml_table
USE TomlUtility, ONLY: GetValue
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFileName = "ReadOptsFromToml_test_1.toml"
TYPE(toml_table), ALLOCATABLE :: table
TYPE(toml_table), POINTER :: node
CHARACTER(:), ALLOCATABLE :: name, engine
INTEGER(I4B) :: fieldType, spaceCompo, timeCompo, origin, stat
LOGICAL(LGT) :: isSpaceCompo, isTimeCompo

CALL e%SetQuietMode(math%yes)
CALL GetValue(table=table, filename=tomlFileName)

! Test 1: all the keys are given
BLOCK
  node => NULL()
  CALL toml_get(table, "u", node, origin=origin, requested=.FALSE., &
                stat=stat)
  CALL AbstractNodeFieldReadOptsFromToml( &
    table=node, name=name, engine=engine, fieldType=fieldType, &
    spaceCompo=spaceCompo, isSpaceCompo=isSpaceCompo, &
    timeCompo=timeCompo, isTimeCompo=isTimeCompo)
  CALL OK(name .EQ. "u", "u: name")
  CALL OK(engine .EQ. "NATIVE_SERIAL", "u: engine")
  CALL OK(fieldType .EQ. TypeFieldOpt%normal, "u: fieldType")
  CALL OK(isSpaceCompo .AND. spaceCompo .EQ. 2, "u: spaceCompo")
  CALL OK(isTimeCompo .AND. timeCompo .EQ. 3, "u: timeCompo")
END BLOCK

! Test 2: no spaceCompo and no timeCompo
BLOCK
  node => NULL()
  CALL toml_get(table, "v", node, origin=origin, requested=.FALSE., &
                stat=stat)
  CALL AbstractNodeFieldReadOptsFromToml( &
    table=node, name=name, engine=engine, fieldType=fieldType, &
    spaceCompo=spaceCompo, isSpaceCompo=isSpaceCompo, &
    timeCompo=timeCompo, isTimeCompo=isTimeCompo)
  CALL OK(name .EQ. "v", "v: name")
  CALL OK((.NOT. isSpaceCompo) .AND. spaceCompo .EQ. 1, &
          "v: spaceCompo not found, default 1")
  CALL OK((.NOT. isTimeCompo) .AND. timeCompo .EQ. 1, &
          "v: timeCompo not found, default 1")
END BLOCK

! Test 3: spaceCompo and timeCompo as vectors
BLOCK
  node => NULL()
  CALL toml_get(table, "w", node, origin=origin, requested=.FALSE., &
                stat=stat)
  CALL AbstractNodeFieldReadOptsFromToml( &
    table=node, name=name, engine=engine, fieldType=fieldType, &
    spaceCompo=spaceCompo, isSpaceCompo=isSpaceCompo, &
    timeCompo=timeCompo, isTimeCompo=isTimeCompo)
  CALL OK(isSpaceCompo .AND. spaceCompo .EQ. 4, &
          "w: first entry of spaceCompo")
  CALL OK(isTimeCompo .AND. timeCompo .EQ. 6, &
          "w: first entry of timeCompo")
END BLOCK

node => NULL()
DEALLOCATE (table)
END PROGRAM main
