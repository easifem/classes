! Initiate_test_7: Initiate with several material properties (propNames)
! - quadrature field: block [2, 1] in the elements of the constant
!   material 1, [2, nips] in those of material 2 (a function of space)
! - nodal field: [2, 1] for material 1, [2, nns] for material 2

PROGRAM main
USE AbstractMaterial_Class, ONLY: AbstractMaterial_
USE AbstractMaterial_Class, ONLY: AbstractMaterialInitiate
USE AbstractMaterial_Class, ONLY: AbstractMaterialPointer_
USE AbstractMesh_Class, ONLY: AbstractMesh_
USE BaseType, ONLY: fevaropt => TypeFEVariableOpt
USE BaseType, ONLY: InterfaceScalarSubroutine
USE BaseType, ONLY: math => TypeMathOpt
USE EngineOpt_Class, ONLY: engineopt => TypeEngineOpt
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE MeshField_Class, ONLY: InitiateQuadraturePoints
USE MeshField_Class, ONLY: MeshField_
USE ScalarField_Class, ONLY: ScalarField_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
USE UserFunction_Class, ONLY: UserFunction_
IMPLICIT NONE

TYPE, EXTENDS(AbstractMaterial_) :: TestMaterial_
END TYPE TestMaterial_

CHARACTER(*), PARAMETER :: tomlFileName = "AbstractMeshField_test.toml"
INTEGER(I4B), PARAMETER :: nsd = 2, medium = 1
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

TYPE(FEDomain_) :: dom
TYPE(FEDOF_) :: fedof, geofedof
TYPE(ScalarField_) :: u
TYPE(MeshField_) :: quadField, obj
TYPE(TestMaterial_), TARGET :: mat1, mat2
TYPE(AbstractMaterialPointer_) :: material(2)
TYPE(String) :: propNames(2)
CLASS(AbstractMesh_), POINTER :: mesh
INTEGER(I4B) :: telements
LOGICAL(LGT) :: isok

CALL Setup()

CALL obj%Initiate(name="props", mesh=mesh, medium=medium, &
                  material=material, propNames=propNames, &
                  defineOn=fevaropt%quadrature, &
                  engine=engineopt%native_serial, quadField=quadField)
CALL OK(obj%GetRank() .EQ. fevaropt%vector .AND. &
        obj%GetDefineOn() .EQ. fevaropt%quadrature, "quadrature: rank")
isok = CheckShapes(isQuad=math%yes)
CALL OK(isok, "quadrature: [2, 1] for material 1, [2, nips] for 2")
CALL obj%DEALLOCATE()

CALL obj%Initiate(name="props", mesh=mesh, medium=medium, &
                  material=material, propNames=propNames, &
                  defineOn=fevaropt%nodal, engine=engineopt%native_serial)
isok = CheckShapes(isQuad=math%no)
CALL OK(isok, "nodal: [2, 1] for material 1, [2, nns] for 2")

CONTAINS

!----------------------------------------------------------------------------
!                                                                CheckShapes
!----------------------------------------------------------------------------

!> Block shape of every element: [2, 1] for material 1, [2, nips] or
! [2, nns] for material 2

FUNCTION CheckShapes(isQuad) RESULT(ans)
  LOGICAL(LGT), INTENT(IN) :: isQuad
  LOGICAL(LGT) :: ans
  INTEGER(I4B) :: iel, sh(4), tsize, qsh(4), qsize, nptrs(16), nns, want

  ans = .TRUE.
  DO iel = 1, telements
    CALL obj%GetShape(globalElement=iel, islocal=math%yes, ans=sh, &
                      tsize=tsize)
    want = 1
    IF (MOD(iel, 2) .EQ. 0 .AND. isQuad) THEN
      CALL quadField%GetShape(globalElement=iel, islocal=math%yes, &
                              ans=qsh, tsize=qsize)
      want = qsh(qsize)
    ELSE IF (MOD(iel, 2) .EQ. 0) THEN
      CALL mesh%GetConnectivity_(globalElement=iel, islocal=math%yes, &
                                 ans=nptrs, tsize=nns)
      want = nns
    END IF
    ans = ans .AND. tsize .EQ. 2 .AND. sh(1) .EQ. 2 .AND. sh(2) .EQ. want
  END DO
  ans = ans .AND. telements .GT. 1
END FUNCTION CheckShapes

!----------------------------------------------------------------------------
!                                                                      Setup
!----------------------------------------------------------------------------

!> Mesh and quadrature points; material 1 (a = 1, b = 2, constant) in
! the odd elements, material 2 (a = x + y, b = 3) in the even elements

SUBROUTINE Setup()
  INTEGER(I4B) :: iel

  CALL e%SetQuietMode(math%yes)
  CALL dom%ImportFromToml(fileName=tomlFileName, tomlName="domain")
  CALL u%ImportFromToml(fedof=fedof, geofedof=geofedof, dom=dom, &
                        fileName=tomlFileName, tomlName="u")
  mesh => dom%GetMeshPointer()
  telements = mesh%GetTotalElements()
  CALL InitiateQuadraturePoints(obj=quadField, fedof=fedof, mesh=mesh, &
                                geofedof=geofedof, &
                                engine=engineopt%native_serial)

  CALL mesh%SetMaterial(medium=medium, material=1)
  DO iel = 2, telements, 2
    CALL mesh%SetMaterial(medium=medium, material=2, globalElement=iel, &
                          islocal=math%yes)
  END DO

  CALL AbstractMaterialInitiate(mat1, name="mat1")
  CALL AbstractMaterialInitiate(mat2, name="mat2")
  CALL AddConstant(mat1, "a", 1.0_DFP)
  CALL AddConstant(mat1, "b", 2.0_DFP)
  CALL AddSumXY(mat2, "a")
  CALL AddConstant(mat2, "b", 3.0_DFP)
  material(1)%ptr => mat1
  material(2)%ptr => mat2
  propNames(1) = "a"
  propNames(2) = "b"
END SUBROUTINE Setup

!----------------------------------------------------------------------------
!                                                                AddConstant
!----------------------------------------------------------------------------

!> A constant scalar property `name` of `mat`

SUBROUTINE AddConstant(mat, name, val)
  TYPE(TestMaterial_), INTENT(INOUT) :: mat
  CHARACTER(*), INTENT(IN) :: name
  REAL(DFP), INTENT(IN) :: val
  TYPE(UserFunction_), POINTER :: func

  CALL mat%AddMaterial(name=name)
  func => mat%GetMaterialPointer(name)
  CALL func%Initiate(name=name, returnType=fevaropt%scalar, &
                     argType=fevaropt%constant)
  CALL func%SetScalarConstantVal(val=val)
  func => NULL()
END SUBROUTINE AddConstant

!----------------------------------------------------------------------------
!                                                                   AddSumXY
!----------------------------------------------------------------------------

!> A scalar property `name` of `mat` equal to x + y

SUBROUTINE AddSumXY(mat, name)
  TYPE(TestMaterial_), INTENT(INOUT) :: mat
  CHARACTER(*), INTENT(IN) :: name
  TYPE(UserFunction_), POINTER :: func
  PROCEDURE(InterfaceScalarSubroutine), POINTER :: fptr

  CALL mat%AddMaterial(name=name)
  func => mat%GetMaterialPointer(name)
  CALL func%Initiate(name=name, returnType=fevaropt%scalar, &
                     argType=fevaropt%space, numArgs=nsd)
  fptr => SumXY
  CALL func%SetScalarFunctionPointer(func=fptr)
  func => NULL()
END SUBROUTINE AddSumXY

!----------------------------------------------------------------------------
!                                                                      SumXY
!----------------------------------------------------------------------------

SUBROUTINE SumXY(args, nargs, ans)
  REAL(DFP), INTENT(IN) :: args(:)
  INTEGER(I4B), INTENT(IN) :: nargs
  REAL(DFP), INTENT(INOUT) :: ans
  ans = args(1) + args(2)
END SUBROUTINE SumXY

END PROGRAM main
