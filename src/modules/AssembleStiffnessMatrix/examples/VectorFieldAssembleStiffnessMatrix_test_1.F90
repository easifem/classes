!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Assemble the stiffness matrix of linear elasticity
!
! The mesh square_3x2.h5 is the square [0, 10] x [0, 10] with two
! Quadrangle4 elements, six nodes and area 100. v is a vector field with
! two components (12 DOFs). The Lame parameters are constant mesh
! fields, lambda = 2 and mu = 0.5.
!
! For a displacement u given at the nodes, the strain energy is
! u^T K u = int(lambda * tr(eps)^2 + 2 * mu * eps : eps). Displacements
! that are linear in x and y are exact on Quadrangle4 elements:
!
!- translation and rotation (-y, x): K u = 0
!- stretch (x, 0): u^T K u = (lambda + 2 mu) * 100 = 300
!- shear (y, x): u^T K u = 4 mu * 100 = 200

PROGRAM main
USE AbstractMesh_Class, ONLY: AbstractMesh_
USE AssembleStiffnessMatrixUtility, ONLY: VectorFieldAssembleStiffnessMatrix
USE BaseType, ONLY: FEVariable_
USE BaseType, ONLY: fevaropt => TypeFEVariableOpt
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: TypeFEVariableConstant
USE BaseType, ONLY: TypeFEVariableScalar
USE EngineOpt_Class, ONLY: engineopt => TypeEngineOpt
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE FEDomain_Class, ONLY: FEDomain_
USE FEVariable_Method, ONLY: NodalVariable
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
TYPE(VectorField_) :: u, w
TYPE(MatrixField_) :: kmat
TYPE(MeshField_) :: lambdaField, muField
CLASS(AbstractMesh_), POINTER :: mesh
REAL(DFP) :: stretch(12), shear(12)
INTEGER(I4B) :: ii

CALL e%SetQuietMode(math%yes)
CALL dom%ImportFromToml(filename=tomlFileName, tomlName="domain")
CALL u%ImportFromToml(fedof=fedof, geofedof=geofedof, dom=dom, &
                      filename=tomlFileName, tomlName="v")
CALL w%Initiate(obj2=u, copyFull=math%no, copyStructure=math%yes)
CALL kmat%Initiate(obj2=u)

mesh => fedof%GetMeshPointer()
CALL NewConstantField(lambdaField, "lambda", 2.0_DFP)
CALL NewConstantField(muField, "mu", 0.5_DFP)

CALL VectorFieldAssembleStiffnessMatrix( &
  tanmat=kmat, nodeField=u, lambdaField=lambdaField, muField=muField, &
  reset=math%yes, scale=1.0_DFP)

! Test 1: rigid body motions give K u = 0
CALL OK(NormKu([1.0_DFP], [0.0_DFP]) .LT. tol, "translation x: K u = 0")
CALL OK(NormKu([0.0_DFP], [1.0_DFP]) .LT. tol, "translation y: K u = 0")
CALL OK(NormKu(-y, x) .LT. tol, "rotation: K u = 0")

! Test 2: strain energy of a stretch and of a shear
CALL OK(ABS(Energy(x, [0.0_DFP]) - 300.0_DFP) .LT. tol, &
        "stretch: u^T K u = (lambda + 2 mu) * area")
CALL OK(ABS(Energy(y, x) - 200.0_DFP) .LT. tol, &
        "shear: u^T K u = 4 mu * area")

! Test 3: K is symmetric, stretch^T K shear = shear^T K stretch
CALL SetU(x, [0.0_DFP])
CALL u%GetMultiple(istart=1, iend=12, stride=1, VALUE=stretch, tsize=ii)
CALL SetU(y, x)
CALL u%GetMultiple(istart=1, iend=12, stride=1, VALUE=shear, tsize=ii)
CALL OK(ABS(Bilinear(stretch, shear) - Bilinear(shear, stretch)) .LT. tol, &
        "K is symmetric")

! Test 4: reset = .FALSE. adds to the matrix, K becomes 2 K
CALL VectorFieldAssembleStiffnessMatrix( &
  tanmat=kmat, nodeField=u, lambdaField=lambdaField, muField=muField, &
  reset=math%no, scale=1.0_DFP)
CALL OK(ABS(Energy(x, [0.0_DFP]) - 600.0_DFP) .LT. tol, &
        "reset = .FALSE.: 2 K")

! Test 5: reset = .TRUE. with scale = 0.5 gives K / 2
CALL VectorFieldAssembleStiffnessMatrix( &
  tanmat=kmat, nodeField=u, lambdaField=lambdaField, muField=muField, &
  reset=math%yes, scale=0.5_DFP)
CALL OK(ABS(Energy(x, [0.0_DFP]) - 150.0_DFP) .LT. tol, &
        "reset = .TRUE., scale = 0.5: K / 2")

! Test 6: lambdaField is Young's modulus E = 2.5 with mu = 1, so
! lambda = mu (E - 2 mu) / (3 mu - E) = 1 and the stretch energy is 300
CALL muField%DEALLOCATE()
CALL lambdaField%DEALLOCATE()
CALL NewConstantField(lambdaField, "E", 2.5_DFP)
CALL NewConstantField(muField, "mu", 1.0_DFP)
CALL VectorFieldAssembleStiffnessMatrix( &
  tanmat=kmat, nodeField=u, lambdaField=lambdaField, muField=muField, &
  reset=math%yes, scale=1.0_DFP, islambdaYoungsModulus=math%yes)
CALL OK(ABS(Energy(x, [0.0_DFP]) - 300.0_DFP) .LT. tol, &
        "islambdaYoungsModulus: stretch energy")

mesh => NULL()
CALL muField%DEALLOCATE()
CALL lambdaField%DEALLOCATE()
CALL kmat%DEALLOCATE()
CALL w%DEALLOCATE()
CALL u%DEALLOCATE()
CALL fedof%DEALLOCATE()
CALL geofedof%DEALLOCATE()
CALL dom%DEALLOCATE()

CONTAINS

! A constant scalar mesh field with the value val in all elements
SUBROUTINE NewConstantField(obj, name, val)
  TYPE(MeshField_), INTENT(INOUT) :: obj
  !! mesh field to initiate
  CHARACTER(*), INTENT(IN) :: name
  !! name of the field
  REAL(DFP), INTENT(IN) :: val
  !! value in all elements

  TYPE(FEVariable_) :: fevar

  CALL obj%Initiate( &
    name=name, fieldType=fieldopt%normal, &
    engine=engineopt%native_serial, defineOn=fevaropt%nodal, &
    varType=fevaropt%constant, rank=fevaropt%scalar, s=[1], mesh=mesh)
  fevar = NodalVariable(val, TypeFEVariableScalar, TypeFEVariableConstant)
  CALL obj%Insert(fevar=fevar)
END SUBROUTINE NewConstantField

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

! Norm of K u
FUNCTION NormKu(ux, uy) RESULT(ans)
  REAL(DFP), INTENT(IN) :: ux(:), uy(:)
  !! displacement at the nodes, see SetU
  REAL(DFP) :: ans
  !! norm of K u

  REAL(DFP) :: ku(12)
  INTEGER(I4B) :: tsize

  CALL SetU(ux, uy)
  CALL kmat%Matvec(x=u, y=w)
  CALL w%GetMultiple(istart=1, iend=12, stride=1, VALUE=ku, tsize=tsize)
  ans = NORM2(ku)
END FUNCTION NormKu

! Strain energy u^T K u
FUNCTION Energy(ux, uy) RESULT(ans)
  REAL(DFP), INTENT(IN) :: ux(:), uy(:)
  !! displacement at the nodes, see SetU
  REAL(DFP) :: ans
  !! u^T K u

  REAL(DFP) :: uu(12)
  INTEGER(I4B) :: tsize

  CALL SetU(ux, uy)
  CALL u%GetMultiple(istart=1, iend=12, stride=1, VALUE=uu, tsize=tsize)
  ans = Bilinear(uu, uu)
END FUNCTION Energy

! a^T K b for DOF arrays a and b of the field u
FUNCTION Bilinear(a, b) RESULT(ans)
  REAL(DFP), INTENT(IN) :: a(12), b(12)
  !! DOF values, in the storage order of u
  REAL(DFP) :: ans
  !! a^T K b

  REAL(DFP) :: kb(12)

  CALL kmat%Matvec(x=b, y=kb)
  ans = DOT_PRODUCT(a, kb)
END FUNCTION Bilinear

END PROGRAM main
