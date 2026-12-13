!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Life cycle of an inactive CatalystAdaptor_
!
! This test shows the calls of a simulation with catalyst:
! ImportFromToml, Initiate, Execute (every time step) and Finalize.
!
! Here catalyst is not requested (isActive = false in case2 of
! ImportFromToml_test_1.toml), so Initiate returns at once and the
! object is not initialized. Execute and Finalize then do nothing.
! The mesh is not read, so an empty FEMesh_ is enough. The results do
! not depend on USE_CATALYST.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE CatalystAdaptor_Class, ONLY: CatalystAdaptor_
USE ExceptionHandler_Class, ONLY: e
USE FEMesh_Class, ONLY: FEMesh_
USE GlobalData, ONLY: DFP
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

CALL e%SetQuietMode(math%yes)
CALL GetValue(table=table, filename=tomlFile)
node => NULL()
CALL toml_get(table, "case2", node)
CALL obj%ImportFromToml(table=node)
node => NULL()

! Test 1: Initiate does nothing if catalyst is not active
BLOCK
  CALL obj%Initiate(mesh=mesh)
  CALL OK(.NOT. obj%isInit, "Initiate (inactive): isInit is false")
  CALL OK(obj%nPoints .EQ. 0, "Initiate (inactive): no mesh data")
  CALL OK(.NOT. ALLOCATED(obj%conn), "Initiate (inactive): no connectivity")
END BLOCK

! Test 2: Execute does nothing if catalyst is not initialized
BLOCK
  CALL obj%Execute(timestep=1, time=0.1_DFP)
  CALL OK(.NOT. obj%isInit, "Execute (inactive): isInit is false")
  CALL OK(obj%nFields .EQ. 0, "Execute (inactive): nFields is zero")
END BLOCK

! Test 3: Finalize keeps isInit false
BLOCK
  CALL obj%Finalize()
  CALL OK(.NOT. obj%isInit, "Finalize (inactive): isInit is false")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
