!> author: Vikas Sharma, Ph. D.
! date: 2026-12-05
! summary: Physical variables of a matrix field
!
! The physical variables of a matrix field are those of its rows.
!
!- The matrix field initiated from the scalar field u has one physical
!  variable "u" with one space component and one time component.
!- The matrix field initiated from the vector field v has one physical
!  variable "v" with two space components and one time component.
!
! GetTotalPhysicalVars, GetPhysicalNames, GetSpaceCompo and GetTimeCompo
! return these values.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: I4B
USE MatrixField_Class, ONLY: MatrixField_
USE ScalarField_Class, ONLY: ScalarField_
USE Test_Method, ONLY: OK
USE VectorField_Class, ONLY: VectorField_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFileName = "MatrixField_test.toml"
TYPE(FEDomain_) :: dom
TYPE(FEDOF_), TARGET :: ufedof, ugeofedof, vfedof, vgeofedof
TYPE(ScalarField_) :: u
TYPE(VectorField_) :: v
TYPE(MatrixField_) :: obj

CALL e%SetQuietMode(math%yes)
CALL dom%ImportFromToml(filename=tomlFileName, tomlName="domain")
CALL u%ImportFromToml(fedof=ufedof, geofedof=ugeofedof, dom=dom, &
                      filename=tomlFileName, tomlName="u")
CALL v%ImportFromToml(fedof=vfedof, geofedof=vgeofedof, dom=dom, &
                      filename=tomlFileName, tomlName="v")

! Test 1: matrix field of a scalar field
BLOCK
  CHARACTER(1) :: names(1)
  INTEGER(I4B) :: compo(1)

  CALL obj%Initiate(obj2=u)
  CALL OK(obj%GetTotalPhysicalVars() .EQ. 1, "u: GetTotalPhysicalVars")
  CALL obj%GetPhysicalNames(ans=names)
  CALL OK(names(1) .EQ. "u", "u: GetPhysicalNames")
  compo = obj%GetSpaceCompo(tPhysicalVars=1)
  CALL OK(compo(1) .EQ. 1, "u: GetSpaceCompo")
  compo = obj%GetTimeCompo(tPhysicalVars=1)
  CALL OK(compo(1) .EQ. 1, "u: GetTimeCompo")
END BLOCK

! Test 2: matrix field of a vector field with two space components
BLOCK
  CHARACTER(1) :: names(1)
  INTEGER(I4B) :: compo(1)

  CALL obj%Initiate(obj2=v)
  CALL OK(obj%GetTotalPhysicalVars() .EQ. 1, "v: GetTotalPhysicalVars")
  CALL obj%GetPhysicalNames(ans=names)
  CALL OK(names(1) .EQ. "v", "v: GetPhysicalNames")
  compo = obj%GetSpaceCompo(tPhysicalVars=1)
  CALL OK(compo(1) .EQ. 2, "v: GetSpaceCompo")
  compo = obj%GetTimeCompo(tPhysicalVars=1)
  CALL OK(compo(1) .EQ. 1, "v: GetTimeCompo")
END BLOCK

CALL obj%DEALLOCATE()
CALL v%DEALLOCATE()
CALL u%DEALLOCATE()
CALL vfedof%DEALLOCATE()
CALL vgeofedof%DEALLOCATE()
CALL ufedof%DEALLOCATE()
CALL ugeofedof%DEALLOCATE()
CALL dom%DEALLOCATE()
END PROGRAM main
