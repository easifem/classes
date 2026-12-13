!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Read the catalyst options from a TOML table
!
! ImportFromToml(table) reads the subtable `catalyst` of table. The
! file ImportFromToml_test_1.toml has three cases:
!
! - case1 gives all the options and an `env` subtable.
! - case2 gives only isActive and frequency = 0. The other options take
!   their defaults, and frequency becomes 1.
! - case3 has no catalyst table. Catalyst stays inactive.
!
! All cases use isActive = false, so the results do not depend on
! USE_CATALYST.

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

! Test 1: case1, all the options are given
BLOCK
  node => NULL()
  CALL toml_get(table, "case1", node)
  CALL obj%ImportFromToml(table=node)

  CALL OK(.NOT. obj%isActive, "case1: isActive")
  CALL OK(.NOT. obj%isInit, "case1: isInit")
  CALL OK(obj%frequency .EQ. 5, "case1: frequency")
  CALL OK(obj%implementation%chars() .EQ. "myimpl", &
          "case1: implementation")
  CALL OK(obj%searchPath%chars() .EQ. "/opt/catalyst", "case1: searchPath")
  CALL OK(obj%channelName%chars() .EQ. "mesh", "case1: channelName")
  CALL OK(SIZE(obj%scripts) .EQ. 2, "case1: number of scripts")
  CALL OK(obj%scripts(2)%chars() .EQ. "./b.py", "case1: scripts(2)")
  CALL OK(SIZE(obj%envNames) .EQ. 1, "case1: number of env variables")
  CALL OK(obj%envNames(1)%chars() .EQ. "CATALYST_EXPORT_DIR", &
          "case1: env name")
  CALL OK(obj%envValues(1)%chars() .EQ. "./results", "case1: env value")
END BLOCK

! Test 2: case2, default values; frequency 0 becomes 1
BLOCK
  node => NULL()
  CALL toml_get(table, "case2", node)
  CALL obj%ImportFromToml(table=node)

  CALL OK(.NOT. obj%isActive, "case2: isActive")
  CALL OK(obj%frequency .EQ. 1, "case2: frequency")
  CALL OK(obj%implementation%chars() .EQ. "paraview", &
          "case2: default implementation")
  CALL OK(obj%searchPath%chars() .EQ. "/usr/lib/catalyst", &
          "case2: default searchPath")
  CALL OK(obj%channelName%chars() .EQ. "grid", "case2: default channelName")
  CALL OK(.NOT. ALLOCATED(obj%envNames), "case2: no env variables")
END BLOCK

! Test 3: case3, no catalyst table; the old options are removed
BLOCK
  node => NULL()
  CALL toml_get(table, "case3", node)
  CALL obj%ImportFromToml(table=node)

  CALL OK(.NOT. obj%isActive, "case3: isActive")
  CALL OK(obj%frequency .EQ. 1, "case3: frequency")
  CALL OK(obj%channelName%chars() .EQ. "", "case3: channelName is empty")
END BLOCK

node => NULL()
CALL obj%DEALLOCATE()
END PROGRAM main
