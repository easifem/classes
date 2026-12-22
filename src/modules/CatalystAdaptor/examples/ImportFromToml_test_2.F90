!> author: Shion Shimizu
! date: 2026-12-22
! summary: Catalyst is not started when the config has no scripts
!
! case4 of ImportFromToml_test_1.toml requests catalyst (isActive is
! true by default) but gives no scripts. ImportFromToml raises a config
! error and sets isActive to false. Initiate then returns at once: it
! does not read the mesh or the scripts. The empty FEMesh_ shows this.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE CatalystAdaptor_Class, ONLY: CatalystAdaptor_
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_ERROR
USE FEMesh_Class, ONLY: FEMesh_
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE tomlf, ONLY: toml_get => get_value
USE tomlf, ONLY: toml_table
USE TomlUtility, ONLY: GetValue
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFile = "./ImportFromToml_test_1.toml"
TYPE(CatalystAdaptor_) :: obj
TYPE(FEMesh_) :: mesh
TYPE(toml_table), ALLOCATABLE :: table
TYPE(toml_table), POINTER :: node
INTEGER(I4B) :: nerr

CALL e%SetQuietMode(math%yes)
CALL e%SetStopOnError(math%no)
CALL GetValue(table=table, filename=tomlFile)

! Test 1: no scripts; a config error, and catalyst is not active
BLOCK
  node => NULL()
  CALL toml_get(table, "case4", node)
  nerr = e%GetCounter(EXCEPTION_ERROR)
  CALL obj%ImportFromToml(table=node)
  node => NULL()

  CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. nerr + 1, &
          "case4: config error")
  CALL OK(.NOT. obj%isActive, "case4: isActive is false")
  CALL OK(.NOT. ALLOCATED(obj%scripts), "case4: no scripts")
END BLOCK

! Test 2: Initiate does nothing
BLOCK
  CALL obj%Initiate(mesh=mesh)
  CALL OK(.NOT. obj%isInit, "Initiate: isInit is false")
  CALL OK(obj%nPoints .EQ. 0, "Initiate: no mesh data")
END BLOCK

CALL e%SetStopOnError(math%yes)
CALL obj%DEALLOCATE()
END PROGRAM main
