!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Mass matrix of a scalar field with a density mesh field
!
! ScalarFieldAssembleMassMatrix(tanmat, nodeField, massDensityField,
! reset, scale) adds scale times the mass matrix with density rho to
! tanmat. Here rho = 3 is a constant mesh field defined at the
! quadrature points (defineOn = quadrature), which the routine needs.
!
! The mesh square_3x2.h5 has two 5 x 10 rectangles {1, 5, 6, 4} and
! {5, 2, 3, 6}. With unit density M(1, 1) = 50 / 9 and the row sums are
! 12.5 (nodes 1 to 4) and 25 (nodes 5 and 6); with rho = 3 all of them
! are three times larger.

PROGRAM main
USE AbstractMesh_Class, ONLY: AbstractMesh_
USE AssembleMassMatrixUtility, ONLY: ScalarFieldAssembleMassMatrix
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
USE MatrixField_Class, ONLY: MatrixField_
USE MeshField_Class, ONLY: MeshField_
USE ScalarField_Class, ONLY: ScalarField_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFileName = "AssembleMassMatrix_test.toml"
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), PARAMETER :: rho = 3.0_DFP
REAL(DFP), PARAMETER :: rowsum(6) = [12.5_DFP, 12.5_DFP, 12.5_DFP, &
                                     12.5_DFP, 25.0_DFP, 25.0_DFP]
TYPE(FEDomain_) :: dom
TYPE(FEDOF_), TARGET :: fedof, geofedof
TYPE(ScalarField_) :: u
TYPE(MatrixField_) :: tanmat
TYPE(MeshField_) :: density
TYPE(FEVariable_) :: fevar
CLASS(AbstractMesh_), POINTER :: mesh
REAL(DFP) :: ones(6), y(6), m11

CALL e%SetQuietMode(math%yes)
CALL dom%ImportFromToml(filename=tomlFileName, tomlName="domain")
CALL u%ImportFromToml(fedof=fedof, geofedof=geofedof, dom=dom, &
                      filename=tomlFileName, tomlName="u")
CALL tanmat%Initiate(obj2=u)
mesh => dom%GetMeshPointer()

! constant density, defined at the quadrature points
CALL density%Initiate( &
  name="rho", fieldType=fieldopt%constant, &
  engine=engineopt%native_serial, defineOn=fevaropt%quadrature, &
  varType=fevaropt%constant, rank=fevaropt%scalar, s=[1], mesh=mesh)
fevar = QuadratureVariable(rho, TypeFEVariableScalar, &
                           TypeFEVariableConstant)
CALL density%Insert(fevar=fevar)

ones = 1.0_DFP

! Test 1: M(1, 1) = rho * 50 / 9
BLOCK
  CALL ScalarFieldAssembleMassMatrix( &
    tanmat=tanmat, nodeField=u, massDensityField=density, &
    reset=math%yes, scale=1.0_DFP)
  CALL tanmat%Get(iNodeNum=1, jNodeNum=1, islocal=math%yes, idof=1, &
                  jdof=1, VALUE=m11)
  CALL OK(ABS(m11 - rho * 50.0_DFP / 9.0_DFP) .LT. tol, "M(1,1)")
END BLOCK

! Test 2: row sums, M * 1 = rho * rowsum
BLOCK
  CALL tanmat%Matvec(x=ones, y=y)
  CALL OK(ALL(ABS(y - rho * rowsum) .LT. tol), "row sums")
END BLOCK

! Test 3: reset and scale
BLOCK
  CALL ScalarFieldAssembleMassMatrix( &
    tanmat=tanmat, nodeField=u, massDensityField=density, &
    reset=math%yes, scale=0.5_DFP)
  CALL tanmat%Matvec(x=ones, y=y)
  CALL OK(ALL(ABS(y - 0.5_DFP * rho * rowsum) .LT. tol), &
          "reset, scale = 0.5")
END BLOCK

NULLIFY (mesh)
CALL density%DEALLOCATE()
CALL tanmat%DEALLOCATE()
CALL u%DEALLOCATE()
CALL fedof%DEALLOCATE()
CALL geofedof%DEALLOCATE()
CALL dom%DEALLOCATE()
END PROGRAM main
