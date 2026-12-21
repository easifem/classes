!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: Stiffness matrix with a material that varies in space
!
! The mesh is the square [0, 10] x [0, 10] with two Quadrangle4 elements,
! x < 5 and x > 5. lambda and mu are mesh fields of two kinds:
!
!- nodal: the value at a node is its x coordinate, the integral is 500
!- quadrature: 1 in element 1 and 3 in element 2, the integral is 200
!
! The strain energy u^T K u of the stretch (x, 0) is the integral of
! lambda + 2 mu. That of the shear (y, x) is 4 times the integral of mu.

PROGRAM main
USE AbstractMesh_Class, ONLY: AbstractMesh_
USE AssembleStiffnessMatrixUtility, ONLY: VectorFieldAssembleStiffnessMatrix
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
USE Test_Method, ONLY: OK
USE VectorField_Class, ONLY: VectorField_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFileName = "AssembleStiffnessMatrix_test.toml"
REAL(DFP), PARAMETER :: tol = 1.0E-6_DFP
! node coordinates of square_3x2.h5
REAL(DFP), PARAMETER :: x(6) = [0.0_DFP, 10.0_DFP, 10.0_DFP, 0.0_DFP, &
                                5.0_DFP, 5.0_DFP]
REAL(DFP), PARAMETER :: y(6) = [0.0_DFP, 0.0_DFP, 10.0_DFP, 10.0_DFP, &
                                0.0_DFP, 10.0_DFP]
TYPE(FEDomain_) :: dom
TYPE(FEDOF_), TARGET :: fedof, geofedof
TYPE(VectorField_) :: u
TYPE(MatrixField_) :: kmat
TYPE(MeshField_) :: nodalField, quadField
CLASS(AbstractMesh_), POINTER :: meshptr

CALL e%SetQuietMode(math%yes)
CALL dom%ImportFromToml(filename=tomlFileName, tomlName="domain")
CALL u%ImportFromToml(fedof=fedof, geofedof=geofedof, dom=dom, &
                      filename=tomlFileName, tomlName="v")
CALL kmat%Initiate(obj2=u)
meshptr => fedof%GetMeshPointer()
CALL NewField(nodalField, fevaropt%nodal, 4)
CALL NewField(quadField, fevaropt%quadrature, &
              fedof%GetMaxTotalQuadraturePoints())

! Test 1: lambda at the nodes, mu at the quadrature points
CALL VectorFieldAssembleStiffnessMatrix( &
  tanmat=kmat, nodeField=u, lambdaField=nodalField, muField=quadField, &
  reset=math%yes, scale=1.0_DFP)
CALL OK(ABS(Energy(x, [0.0_DFP]) - 900.0_DFP) .LT. tol, &
        "nodal lambda, quadrature mu: stretch energy")
CALL OK(ABS(Energy(y, x) - 800.0_DFP) .LT. tol, &
        "nodal lambda, quadrature mu: shear energy")

! Test 2: lambda at the quadrature points, mu at the nodes
CALL VectorFieldAssembleStiffnessMatrix( &
  tanmat=kmat, nodeField=u, lambdaField=quadField, muField=nodalField, &
  reset=math%yes, scale=1.0_DFP)
CALL OK(ABS(Energy(x, [0.0_DFP]) - 1200.0_DFP) .LT. tol, &
        "quadrature lambda, nodal mu: stretch energy")
CALL OK(ABS(Energy(y, x) - 2000.0_DFP) .LT. tol, &
        "quadrature lambda, nodal mu: shear energy")

meshptr => NULL()
CALL nodalField%DEALLOCATE()
CALL quadField%DEALLOCATE()
CALL kmat%DEALLOCATE()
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

! u = (ux, uy) at the nodes; an array of size 1 is the same at all nodes
SUBROUTINE SetU(ux, uy)
  REAL(DFP), INTENT(IN) :: ux(:)
  !! x component, size 1 or 6
  REAL(DFP), INTENT(IN) :: uy(:)
  !! y component, size 1 or 6

  INTEGER(I4B) :: inode

  DO inode = 1, 6
    CALL u%Set(globalNode=inode, islocal=math%yes, &
               VALUE=[ux(MIN(inode, SIZE(ux))), uy(MIN(inode, SIZE(uy)))])
  END DO
END SUBROUTINE SetU

! Strain energy u^T K u
FUNCTION Energy(ux, uy) RESULT(ans)
  REAL(DFP), INTENT(IN) :: ux(:), uy(:)
  !! displacement at the nodes, see SetU
  REAL(DFP) :: ans
  !! u^T K u

  REAL(DFP) :: uu(12), ku(12)
  INTEGER(I4B) :: tsize

  CALL SetU(ux, uy)
  CALL u%GetMultiple(istart=1, iend=12, stride=1, VALUE=uu, tsize=tsize)
  CALL kmat%Matvec(x=uu, y=ku)
  ans = DOT_PRODUCT(uu, ku)
END FUNCTION Energy

END PROGRAM main
