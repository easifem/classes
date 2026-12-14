!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Deallocate a CatalystAdaptor_ object
!
! Deallocate finalizes catalyst if needed, deallocates all arrays and
! resets the options: isActive becomes false, frequency becomes 1 and
! the strings become empty. The options are read from
! ImportFromToml_test_1.toml.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE CatalystAdaptor_Class, ONLY: CatalystAdaptor_
USE ExceptionHandler_Class, ONLY: e
USE Test_Method, ONLY: OK
USE tomlf, ONLY: toml_get => get_value
USE tomlf, ONLY: toml_table
USE TomlUtility, ONLY: GetValue
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFile = "./ImportFromToml_test_1.toml"
TYPE(CatalystAdaptor_) :: obj
TYPE(toml_table), ALLOCATABLE :: table
TYPE(toml_table), POINTER :: node

CALL e%SetQuietMode(math%yes)
CALL GetValue(table=table, filename=tomlFile)
node => NULL()
CALL toml_get(table, "case1", node)
CALL obj%ImportFromToml(table=node)
node => NULL()

! Test 1: Deallocate resets the options and frees the arrays
BLOCK
  CALL obj%DEALLOCATE()

  CALL OK(.NOT. obj%isActive, "Deallocate: isActive")
  CALL OK(.NOT. obj%isInit, "Deallocate: isInit")
  CALL OK(obj%frequency .EQ. 1, "Deallocate: frequency")
  CALL OK(obj%nFields .EQ. 0, "Deallocate: nFields")
  CALL OK(obj%implementation%chars() .EQ. "", "Deallocate: implementation")
  CALL OK(obj%channelName%chars() .EQ. "", "Deallocate: channelName")
  CALL OK(.NOT. ALLOCATED(obj%scripts), "Deallocate: scripts")
  CALL OK(.NOT. ALLOCATED(obj%envNames), "Deallocate: envNames")
  CALL OK(.NOT. ALLOCATED(obj%envValues), "Deallocate: envValues")
END BLOCK

END PROGRAM main
