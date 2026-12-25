!> author: Shion Shimizu
! date: 2026-12-25
! summary: ImportFromToml reads scalingOpt from a toml table
!
! The value is stored as its first letter in upper case. The key is
! optional: a table without it gives the default "M" and an empty value
! gives a blank. ImportFromToml first deallocates the object. The
! generic also reads a named table of a toml file.

PROGRAM main
USE AbstractStfemAlgorithm1_Class, ONLY: AbstractStfemAlgorithm1_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE tomlf, ONLY: toml_get => get_value
USE tomlf, ONLY: toml_table
USE TomlUtility, ONLY: GetValue
IMPLICIT NONE

TYPE(AbstractStfemAlgorithm1_) :: obj
TYPE(toml_table), ALLOCATABLE :: table
TYPE(toml_table), POINTER :: node
INTEGER(I4B) :: origin, stat
CHARACTER(*), PARAMETER :: filename = "ImportFromToml_test_1.toml"

CALL e%SetQuietMode(math%yes)

CALL GetValue(table=table, filename=filename)
node => NULL()

! Test 1: a lower-case option is stored in upper case
BLOCK
  CALL toml_get(table, "algoK", node, origin=origin, &
                requested=math%no, stat=stat)
  CALL obj%ImportFromToml(table=node)
  CALL OK(obj%scalingOpt .EQ. "K", "scalingOpt k is read as K")
END BLOCK

! Test 2: only the first character of the option is kept
BLOCK
  CALL toml_get(table, "algoMass", node, origin=origin, &
                requested=math%no, stat=stat)
  CALL obj%ImportFromToml(table=node)
  CALL OK(obj%scalingOpt .EQ. "M", "scalingOpt Mass is read as M")
END BLOCK

! Test 3: ImportFromToml first deallocates the object
BLOCK
  CALL obj%AllocateData(nnt=2)
  obj%isInit = math%yes
  CALL toml_get(table, "algoI", node, origin=origin, &
                requested=math%no, stat=stat)
  CALL obj%ImportFromToml(table=node)
  CALL OK(obj%scalingOpt .EQ. "I", "scalingOpt I is read as I")
  CALL OK(.NOT. ALLOCATED(obj%dis), "old data is deallocated")
  CALL OK(.NOT. obj%IsInitiated(), "isInit is reset")
END BLOCK

! Test 4: a missing key gives the default M
BLOCK
  CALL toml_get(table, "algoDefault", node, origin=origin, &
                requested=math%no, stat=stat)
  CALL obj%ImportFromToml(table=node)
  CALL OK(obj%scalingOpt .EQ. "M", "no scalingOpt gives M")
END BLOCK

! Test 5: an empty value gives a blank
BLOCK
  CALL toml_get(table, "algoEmpty", node, origin=origin, &
                requested=math%no, stat=stat)
  CALL obj%ImportFromToml(table=node)
  CALL OK(obj%scalingOpt .EQ. " ", "empty scalingOpt gives a blank")
END BLOCK

! Test 6: read a named table of the file
BLOCK
  CALL obj%ImportFromToml(tomlName="algoK", filename=filename)
  CALL OK(obj%scalingOpt .EQ. "K", "[algoK] by name gives K")
  CALL obj%ImportFromToml(tomlName="algoDefault", filename=filename)
  CALL OK(obj%scalingOpt .EQ. "M", "[algoDefault] by name gives M")
END BLOCK

node => NULL()
DEALLOCATE (table)
CALL obj%DEALLOCATE()
END PROGRAM main
