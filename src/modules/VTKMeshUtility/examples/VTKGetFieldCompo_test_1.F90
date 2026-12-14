!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: VTKGetFieldCompo gives 1 for a scalar and 3 for a vector field

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_INFORMATION
USE FEDOF_Class, ONLY: FEDOF_
USE FEDomain_Class, ONLY: FEDomain_
USE ScalarField_Class, ONLY: ScalarField_
USE Test_Method, ONLY: OK
USE VectorField_Class, ONLY: VectorField_
USE VTKMeshUtility, ONLY: VTKGetFieldCompo
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFileName = "VTKMeshUtility_test.toml"
TYPE(FEDomain_) :: dom
TYPE(FEDOF_) :: ufedof, ugeofedof, vfedof, vgeofedof
TYPE(ScalarField_) :: u
TYPE(VectorField_) :: v

CALL e%SetQuietMode(EXCEPTION_INFORMATION, math%yes)

CALL dom%ImportFromToml(filename=tomlFileName, tomlName="domain")
CALL u%ImportFromToml(fedof=ufedof, geofedof=ugeofedof, dom=dom, &
                      filename=tomlFileName, tomlName="u")
CALL v%ImportFromToml(fedof=vfedof, geofedof=vgeofedof, dom=dom, &
                      filename=tomlFileName, tomlName="v")

! Test 1: a scalar field has one VTK component
BLOCK
  CALL OK(VTKGetFieldCompo(u) .EQ. 1, "ScalarField_ gives 1")
END BLOCK

! Test 2: a vector field has three VTK components, even in 2D
BLOCK
  CALL OK(VTKGetFieldCompo(v) .EQ. 3, "VectorField_ gives 3")
END BLOCK

CALL u%DEALLOCATE()
CALL v%DEALLOCATE()
CALL ufedof%DEALLOCATE()
CALL ugeofedof%DEALLOCATE()
CALL vfedof%DEALLOCATE()
CALL vgeofedof%DEALLOCATE()
CALL dom%DEALLOCATE()
END PROGRAM main
