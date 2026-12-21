!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: Mass matrix with a density that varies in space
!
! The mesh is the square [0, 10] x [0, 10] with two Quadrangle4 elements,
! x < 5 and x > 5. The sum of all entries of the mass matrix is the
! integral of the density rho:
!
!- rho = x, given at the four nodes of an element: 500
!- rho = 1 in element 1 and 3 in element 2, given at the quadrature
!  points: 50 + 150 = 200
!
! u has order 1. u2 has order 2, so its elements have nine DOFs while
! the nodal density still has four values, one per node of the geometry.

PROGRAM main
USE AbstractMesh_Class, ONLY: AbstractMesh_
USE AssembleMassMatrixUtility, ONLY: ScalarFieldAssembleMassMatrix
USE BaseType, ONLY: FEVariable_
USE BaseType, ONLY: fevaropt => TypeFEVariableOpt
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: TypeFEVariableScalar
USE BaseType, ONLY: TypeFEVariableSpace
USE EngineOpt_Class, ONLY: engineopt => TypeEngineOpt
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE FEDomain_Class, ONLY: FEDomain_
USE FEVariable_Method, ONLY: NodalVariable
USE FEVariable_Method, ONLY: QuadratureVariable
USE FieldOpt_Class, ONLY: fieldopt => TypeFieldOpt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE MatrixField_Class, ONLY: MatrixField_
USE MeshField_Class, ONLY: MeshField_
USE ScalarField_Class, ONLY: ScalarField_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFileName = "AssembleMassMatrix_test.toml"
REAL(DFP), PARAMETER :: tol = 1.0E-8_DFP
TYPE(FEDomain_) :: dom
CLASS(AbstractMesh_), POINTER :: meshptr

CALL e%SetQuietMode(math%yes)
CALL dom%ImportFromToml(filename=tomlFileName, tomlName="domain")
meshptr => dom%GetMeshPointer()

CALL CheckSum("u")
CALL CheckSum("u2")

meshptr => NULL()
CALL dom%DEALLOCATE()

CONTAINS

! Assemble the mass matrix of the field in the table tomlName and check
! the sum of its entries for the two kinds of density
SUBROUTINE CheckSum(tomlName)
  CHARACTER(*), INTENT(IN) :: tomlName
  !! name of the table of the scalar field

  TYPE(FEDOF_), TARGET :: fedof, geofedof
  TYPE(ScalarField_) :: u
  TYPE(MatrixField_) :: tanmat
  TYPE(MeshField_) :: density
  REAL(DFP), ALLOCATABLE :: ones(:), y(:)
  INTEGER(I4B) :: tdof

  CALL u%ImportFromToml(fedof=fedof, geofedof=geofedof, dom=dom, &
                        filename=tomlFileName, tomlName=tomlName)
  CALL tanmat%Initiate(obj2=u)
  tdof = fedof%GetTotalDOF()
  ALLOCATE (ones(tdof), y(tdof))
  ones = 1.0_DFP

  CALL NewField(density, fevaropt%nodal, 4)
  CALL ScalarFieldAssembleMassMatrix( &
    tanmat=tanmat, nodeField=u, massDensityField=density, &
    reset=math%yes, scale=1.0_DFP)
  CALL tanmat%Matvec(x=ones, y=y)
  CALL OK(ABS(SUM(y) - 500.0_DFP) .LT. tol, tomlName//": nodal density")
  CALL density%DEALLOCATE()

  CALL NewField(density, fevaropt%quadrature, &
                fedof%GetMaxTotalQuadraturePoints())
  CALL ScalarFieldAssembleMassMatrix( &
    tanmat=tanmat, nodeField=u, massDensityField=density, &
    reset=math%yes, scale=1.0_DFP)
  CALL tanmat%Matvec(x=ones, y=y)
  CALL OK(ABS(SUM(y) - 200.0_DFP) .LT. tol, &
          tomlName//": density at quadrature points")
  CALL density%DEALLOCATE()

  DEALLOCATE (ones, y)
  CALL tanmat%DEALLOCATE()
  CALL u%DEALLOCATE()
  CALL fedof%DEALLOCATE()
  CALL geofedof%DEALLOCATE()
END SUBROUTINE CheckSum

! A scalar mesh field that varies in space. If defineOn is nodal, the
! value at a node is its x coordinate. If it is quadrature, the value is
! 1 at all points of element 1 and 3 at all points of element 2.
SUBROUTINE NewField(obj, defineOn, tvalue)
  TYPE(MeshField_), INTENT(INOUT) :: obj
  !! mesh field to initiate
  INTEGER(I4B), INTENT(IN) :: defineOn
  !! nodal or quadrature
  INTEGER(I4B), INTENT(IN) :: tvalue
  !! number of values in an element

  TYPE(FEVariable_) :: fevar
  REAL(DFP) :: xij(3, 4), val(tvalue)
  INTEGER(I4B) :: iel, nrow, ncol

  CALL obj%Initiate( &
    name="field", fieldType=fieldopt%normal, &
    engine=engineopt%native_serial, defineOn=defineOn, &
    varType=fevaropt%space, rank=fevaropt%scalar, s=[tvalue], mesh=meshptr)

  DO iel = 1, 2
    IF (defineOn .EQ. fevaropt%nodal) THEN
      CALL meshptr%GetNodeCoord(nodeCoord=xij, nrow=nrow, ncol=ncol, &
                                islocal=math%yes, globalElement=iel)
      val = xij(1, 1:tvalue)
      fevar = NodalVariable(val, TypeFEVariableScalar, TypeFEVariableSpace)
    ELSE
      val = REAL(2 * iel - 1, DFP)
      fevar = QuadratureVariable(val, TypeFEVariableScalar, &
                                 TypeFEVariableSpace)
    END IF
    CALL obj%Insert(globalElement=iel, islocal=math%yes, fevar=fevar)
  END DO
END SUBROUTINE NewField

END PROGRAM main
