!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: Diffusion matrix with a coefficient that varies in space
!
! The mesh is the square [0, 10] x [0, 10] with two Quadrangle4 elements,
! x < 5 and x > 5. For the vector x of the node coordinates,
! x^T K x is the integral of the coefficient k:
!
!- k = x, given at the nodes: 500
!- k = 1 in element 1 and 3 in element 2, given at the quadrature points:
!  50 + 150 = 200

PROGRAM main
USE AbstractMesh_Class, ONLY: AbstractMesh_
USE AssembleDiffusionMatrixUtility, ONLY: ScalarFieldAssembleDiffusionMatrix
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

CHARACTER(*), PARAMETER :: tomlFileName = &
                           "AssembleDiffusionMatrix_test.toml"
REAL(DFP), PARAMETER :: tol = 1.0E-8_DFP
REAL(DFP), PARAMETER :: xc(6) = [0.0_DFP, 10.0_DFP, 10.0_DFP, 0.0_DFP, &
                                 5.0_DFP, 5.0_DFP]
TYPE(FEDomain_) :: dom
TYPE(FEDOF_), TARGET :: fedof, geofedof
TYPE(ScalarField_) :: u
TYPE(MatrixField_) :: tanmat
TYPE(MeshField_) :: diffCoeff
CLASS(AbstractMesh_), POINTER :: meshptr
REAL(DFP) :: ones(6), y(6)

CALL e%SetQuietMode(math%yes)
CALL dom%ImportFromToml(filename=tomlFileName, tomlName="domain")
CALL u%ImportFromToml(fedof=fedof, geofedof=geofedof, dom=dom, &
                      filename=tomlFileName, tomlName="u")
CALL tanmat%Initiate(obj2=u)
meshptr => fedof%GetMeshPointer()
ones = 1.0_DFP

! Test 1: k = x at the nodes
BLOCK
  CALL NewField(diffCoeff, fevaropt%nodal, 4)
  CALL ScalarFieldAssembleDiffusionMatrix( &
    tanmat=tanmat, nodeField=u, diffCoeffField=diffCoeff, &
    reset=math%yes, scale=1.0_DFP)
  CALL tanmat%Matvec(x=xc, y=y)
  CALL OK(ABS(DOT_PRODUCT(xc, y) - 500.0_DFP) .LT. tol, &
          "nodal: x^T K x = integral of k")
  CALL tanmat%Matvec(x=ones, y=y)
  CALL OK(ALL(ABS(y) .LT. tol), "nodal: K 1 = 0")
  CALL diffCoeff%DEALLOCATE()
END BLOCK

! Test 2: k = 1 and 3 at the quadrature points
BLOCK
  CALL NewField(diffCoeff, fevaropt%quadrature, &
                fedof%GetMaxTotalQuadraturePoints())
  CALL ScalarFieldAssembleDiffusionMatrix( &
    tanmat=tanmat, nodeField=u, diffCoeffField=diffCoeff, &
    reset=math%yes, scale=1.0_DFP)
  CALL tanmat%Matvec(x=xc, y=y)
  CALL OK(ABS(DOT_PRODUCT(xc, y) - 200.0_DFP) .LT. tol, &
          "quadrature: x^T K x = integral of k")
  CALL diffCoeff%DEALLOCATE()
END BLOCK

meshptr => NULL()
CALL tanmat%DEALLOCATE()
CALL u%DEALLOCATE()
CALL fedof%DEALLOCATE()
CALL geofedof%DEALLOCATE()
CALL dom%DEALLOCATE()

CONTAINS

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
