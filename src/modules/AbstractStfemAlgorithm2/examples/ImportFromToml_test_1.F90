!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: ImportFromToml reads scalingOpt from a toml table

PROGRAM main
USE AbstractStfemAlgorithm2_Class, ONLY: AbstractStfemAlgorithm2_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE tomlf, ONLY: toml_get => get_value
USE tomlf, ONLY: toml_table
USE TomlUtility, ONLY: GetValue
IMPLICIT NONE

TYPE(AbstractStfemAlgorithm2_) :: obj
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

node => NULL()
DEALLOCATE (table)
CALL obj%DEALLOCATE()
END PROGRAM main
