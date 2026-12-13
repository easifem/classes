!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Assemble the diffusion matrix of a scalar field
!
! ScalarFieldAssembleDiffusionMatrix(tanmat, nodeField, diffCoeffField,
! reset, scale) adds scale * K to tanmat, where
!
!   K(I, J) = integral k grad N_I . grad N_J dx
!
! on all elements of the mesh of nodeField. With reset = .TRUE.,
! tanmat is set to zero first.
!
! The mesh is the square [0, 10] x [0, 10] (two Quadrangle4 elements,
! area 100) and k = 2 is a constant mesh field. For the nodal vectors
! x and y of the node coordinates:
!
!- K 1 = 0 (a constant has no gradient),
!- x^T K x = y^T K y = k * area = 200,
!- x^T K y = 0.
!
! A second call with reset = .FALSE. and scale = 0.5 adds 0.5 K.

PROGRAM main
USE AbstractMesh_Class, ONLY: AbstractMesh_
USE AssembleDiffusionMatrixUtility, ONLY: ScalarFieldAssembleDiffusionMatrix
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
USE MatrixField_Class, ONLY: MatrixField_
USE MeshField_Class, ONLY: MeshField_
USE ScalarField_Class, ONLY: ScalarField_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFileName = &
                           "AssembleDiffusionMatrix_test.toml"
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), PARAMETER :: kval = 2.0_DFP
REAL(DFP), PARAMETER :: area = 100.0_DFP
REAL(DFP), PARAMETER :: xc(6) = [0.0_DFP, 10.0_DFP, 10.0_DFP, 0.0_DFP, &
                                 5.0_DFP, 5.0_DFP]
REAL(DFP), PARAMETER :: yc(6) = [0.0_DFP, 0.0_DFP, 10.0_DFP, 10.0_DFP, &
                                 0.0_DFP, 10.0_DFP]
TYPE(FEDomain_) :: dom
TYPE(FEDOF_), TARGET :: fedof, geofedof
TYPE(ScalarField_) :: u
TYPE(MatrixField_) :: tanmat
TYPE(MeshField_) :: diffCoeff
TYPE(FEVariable_) :: fevar
CLASS(AbstractMesh_), POINTER :: meshptr
REAL(DFP) :: ones(6), y(6)

CALL e%SetQuietMode(math%yes)
CALL dom%ImportFromToml(filename=tomlFileName, tomlName="domain")
CALL u%ImportFromToml(fedof=fedof, geofedof=geofedof, dom=dom, &
                      filename=tomlFileName, tomlName="u")
CALL tanmat%Initiate(obj2=u)

! k = 2, the same in every element
meshptr => fedof%GetMeshPointer()
CALL diffCoeff%Initiate( &
  name="k", fieldType=fieldopt%constant, &
  engine=engineopt%native_serial, defineOn=fevaropt%nodal, &
  varType=fevaropt%constant, rank=fevaropt%scalar, s=[1], mesh=meshptr)
fevar = NodalVariable(kval, TypeFEVariableScalar, TypeFEVariableConstant)
CALL diffCoeff%Insert(globalElement=1, islocal=math%yes, fevar=fevar)

ones = 1.0_DFP

! Test 1: reset and assemble K
BLOCK
  CALL tanmat%Set(VALUE=5.0_DFP)
  CALL ScalarFieldAssembleDiffusionMatrix( &
    tanmat=tanmat, nodeField=u, diffCoeffField=diffCoeff, &
    reset=math%yes, scale=1.0_DFP)

  CALL tanmat%Matvec(x=ones, y=y)
  CALL OK(ALL(ABS(y) .LT. tol), "K 1 = 0")

  CALL tanmat%Matvec(x=xc, y=y)
  CALL OK(ABS(DOT_PRODUCT(xc, y) - kval * area) .LT. tol, &
          "x^T K x = k * area")
  CALL OK(ABS(DOT_PRODUCT(yc, y)) .LT. tol, "y^T K x = 0")

  CALL tanmat%Matvec(x=yc, y=y)
  CALL OK(ABS(DOT_PRODUCT(yc, y) - kval * area) .LT. tol, &
          "y^T K y = k * area")
END BLOCK

! Test 2: no reset, scale = 0.5 adds 0.5 K
BLOCK
  CALL ScalarFieldAssembleDiffusionMatrix( &
    tanmat=tanmat, nodeField=u, diffCoeffField=diffCoeff, &
    reset=math%no, scale=0.5_DFP)

  CALL tanmat%Matvec(x=xc, y=y)
  CALL OK(ABS(DOT_PRODUCT(xc, y) - 1.5_DFP * kval * area) .LT. tol, &
          "no reset: x^T (K + 0.5 K) x")
  CALL tanmat%Matvec(x=ones, y=y)
  CALL OK(ALL(ABS(y) .LT. tol), "no reset: (K + 0.5 K) 1 = 0")
END BLOCK

meshptr => NULL()
CALL diffCoeff%DEALLOCATE()
CALL tanmat%DEALLOCATE()
CALL u%DEALLOCATE()
CALL fedof%DEALLOCATE()
CALL geofedof%DEALLOCATE()
CALL dom%DEALLOCATE()
END PROGRAM main
