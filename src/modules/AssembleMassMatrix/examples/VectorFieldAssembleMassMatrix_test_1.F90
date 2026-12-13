!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Mass matrix of a vector field with a density mesh field
!
! VectorFieldAssembleMassMatrix(tanmat, nodeField, massDensityField,
! reset, scale) adds scale times the mass matrix with density rho to
! tanmat. Each space component gets the scalar mass matrix, and two
! different components are not coupled. Here rho = 3 is a constant mesh
! field defined at the quadrature points (defineOn = quadrature).
!
! v has two space components on the six nodes of square_3x2.h5 (two
! 5 x 10 rectangles {1, 5, 6, 4} and {5, 2, 3, 6}), so tanmat is
! 12 x 12. For one component, with unit density:
!
!- M(1, 1) = 50 / 9, M(5, 5) = 100 / 9,
!- M(1, 5) = 25 / 9 (nodes on one edge),
!- M(1, 6) = 25 / 18 (opposite nodes).
!
! The row sums are 12.5 (nodes 1 to 4) and 25 (nodes 5 and 6), for each
! component; the sum of all entries is 2 * rho * 100.

PROGRAM main
USE AbstractMesh_Class, ONLY: AbstractMesh_
USE AssembleMassMatrixUtility, ONLY: VectorFieldAssembleMassMatrix
USE BaseType, ONLY: fevaropt => TypeFEVariableOpt
USE BaseType, ONLY: FEVariable_
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: TypeFEVariableConstant
USE BaseType, ONLY: TypeFEVariableScalar
USE EngineOpt_Class, ONLY: engineopt => TypeEngineOpt
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE FEDomain_Class, ONLY: FEDomain_
USE FEVariable_Method, ONLY: QuadratureVariable
USE FieldOpt_Class, ONLY: fieldopt => TypeFieldOpt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE MatrixField_Class, ONLY: MatrixField_
USE MeshField_Class, ONLY: MeshField_
USE Test_Method, ONLY: OK
USE VectorField_Class, ONLY: VectorField_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFileName = "AssembleMassMatrix_test.toml"
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), PARAMETER :: rho = 3.0_DFP
TYPE(FEDomain_) :: dom
TYPE(FEDOF_), TARGET :: fedof, geofedof
TYPE(VectorField_) :: v
TYPE(MatrixField_) :: tanmat
TYPE(MeshField_) :: density
TYPE(FEVariable_) :: fevar
CLASS(AbstractMesh_), POINTER :: mesh
REAL(DFP) :: ones(12), y(12)

CALL e%SetQuietMode(math%yes)
CALL dom%ImportFromToml(filename=tomlFileName, tomlName="domain")
CALL v%ImportFromToml(fedof=fedof, geofedof=geofedof, dom=dom, &
                      filename=tomlFileName, tomlName="v")
CALL tanmat%Initiate(obj2=v)
mesh => dom%GetMeshPointer()

! constant density, defined at the quadrature points
CALL density%Initiate( &
  name="rho", fieldType=fieldopt%constant, &
  engine=engineopt%native_serial, defineOn=fevaropt%quadrature, &
  varType=fevaropt%constant, rank=fevaropt%scalar, s=[1], mesh=mesh)
fevar = QuadratureVariable(rho, TypeFEVariableScalar, &
                           TypeFEVariableConstant)
CALL density%Insert(fevar=fevar)

CALL VectorFieldAssembleMassMatrix( &
  tanmat=tanmat, nodeField=v, massDensityField=density, &
  reset=math%yes, scale=1.0_DFP)

! Test 1: each component gets rho times the scalar mass matrix
BLOCK
  CALL OK(ABS(GetEntry(1, 1, 1, 1) - rho * 50.0_DFP / 9.0_DFP) .LT. tol, &
          "M(1x,1x)")
  CALL OK(ABS(GetEntry(1, 1, 2, 2) - rho * 50.0_DFP / 9.0_DFP) .LT. tol, &
          "M(1y,1y)")
  CALL OK(ABS(GetEntry(5, 5, 2, 2) - rho * 100.0_DFP / 9.0_DFP) &
          .LT. tol, "M(5y,5y)")
  CALL OK(ABS(GetEntry(1, 5, 1, 1) - rho * 25.0_DFP / 9.0_DFP) .LT. tol, &
          "M(1x,5x)")
  CALL OK(ABS(GetEntry(1, 6, 2, 2) - rho * 25.0_DFP / 18.0_DFP) &
          .LT. tol, "M(1y,6y)")
END BLOCK

! Test 2: two components are not coupled
BLOCK
  CALL OK(ABS(GetEntry(1, 1, 1, 2)) .LT. tol, "M(1x,1y) = 0")
  CALL OK(ABS(GetEntry(1, 5, 2, 1)) .LT. tol, "M(1y,5x) = 0")
END BLOCK

! Test 3: the sum of all entries is 2 * rho * area
BLOCK
  ones = 1.0_DFP
  CALL tanmat%Matvec(x=ones, y=y)
  CALL OK(ABS(SUM(y) - 2.0_DFP * rho * 100.0_DFP) .LT. tol, &
          "sum = 2 * rho * area")
END BLOCK

! Test 4: reset and scale
BLOCK
  CALL VectorFieldAssembleMassMatrix( &
    tanmat=tanmat, nodeField=v, massDensityField=density, &
    reset=math%yes, scale=2.0_DFP)
  CALL OK(ABS(GetEntry(1, 1, 1, 1) - 2.0_DFP * rho * 50.0_DFP / 9.0_DFP) &
          .LT. tol, "reset, scale = 2")
END BLOCK

NULLIFY (mesh)
CALL density%DEALLOCATE()
CALL tanmat%DEALLOCATE()
CALL v%DEALLOCATE()
CALL fedof%DEALLOCATE()
CALL geofedof%DEALLOCATE()
CALL dom%DEALLOCATE()

CONTAINS

! Entry of tanmat at (node i, component idof), (node j, component jdof)
FUNCTION GetEntry(i, j, idof, jdof) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: i, j, idof, jdof
  REAL(DFP) :: ans

  CALL tanmat%Get(iNodeNum=i, jNodeNum=j, islocal=math%yes, idof=idof, &
                  jdof=jdof, VALUE=ans)
END FUNCTION GetEntry

END PROGRAM main
