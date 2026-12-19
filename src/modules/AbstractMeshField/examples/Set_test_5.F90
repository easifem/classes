! Set_test_5: Set with several material properties (propNames)
! - quadrature field: material 1 gives [1, 2] once per element, material
!   2 gives a = x + y at the quadrature points and b = 3
! - nodal field: the same at the nodes of the element
! - a second Set after a change of a property refills the field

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
TYPE(UserFunction_), POINTER :: fa

CALL Setup()

CALL obj%Initiate(name="props", mesh=mesh, medium=medium, &
                  material=material, propNames=propNames, &
                  defineOn=fevaropt%quadrature, &
                  engine=engineopt%native_serial, quadField=quadField)
CALL obj%Set(medium=medium, material=material, propNames=propNames, &
             quadField=quadField)
isok = CheckValues(isQuad=math%yes, a1=1.0_DFP)
CALL OK(isok, "quadrature: a, b of both materials")

fa => mat1%GetMaterialPointer("a")
CALL fa%SetScalarConstantVal(val=10.0_DFP)
CALL obj%Set(medium=medium, material=material, propNames=propNames, &
             quadField=quadField)
isok = CheckValues(isQuad=math%yes, a1=10.0_DFP)
CALL OK(isok, "quadrature: Set again after a = 10 in material 1")
CALL fa%SetScalarConstantVal(val=1.0_DFP)
fa => NULL()
CALL obj%DEALLOCATE()

CALL obj%Initiate(name="props", mesh=mesh, medium=medium, &
                  material=material, propNames=propNames, &
                  defineOn=fevaropt%nodal, engine=engineopt%native_serial)
CALL obj%Set(medium=medium, material=material, propNames=propNames)
isok = CheckValues(isQuad=math%no, a1=1.0_DFP)
CALL OK(isok, "nodal: a, b of both materials")

CONTAINS

!----------------------------------------------------------------------------
!                                                                CheckValues
!----------------------------------------------------------------------------

!> Block of every element: [a1, 2] for material 1; [x + y, 3] at the
! points (quadrature points or nodes) for material 2

FUNCTION CheckValues(isQuad, a1) RESULT(ans)
  LOGICAL(LGT), INTENT(IN) :: isQuad
  REAL(DFP), INTENT(IN) :: a1
  LOGICAL(LGT) :: ans
  INTEGER(I4B) :: iel, nrow, ncol, mrow, mcol, nptrs(16), nns
  REAL(DFP) :: val(2, 16), xij(3, 16)

  ans = telements .GT. 1
  iel_loop: DO iel = 1, telements
    CALL obj%GetElementValue_(globalElement=iel, islocal=math%yes, &
                              ans=val, nrow=nrow, ncol=ncol)
    IF (MOD(iel, 2) .EQ. 1) THEN
      ans = ans .AND. nrow .EQ. 2 .AND. ncol .EQ. 1 .AND. &
            ABS(val(1, 1) - a1) .LT. tol .AND. &
            ABS(val(2, 1) - 2.0_DFP) .LT. tol
      CYCLE iel_loop
    END IF
    xij = 0.0_DFP
    IF (isQuad) THEN
      CALL quadField%GetSpaceVectorField_(globalElement=iel, ans=xij, &
                                          nrow=mrow, ncol=mcol, &
                                          islocal=math%yes)
    ELSE
      CALL mesh%GetConnectivity_(globalElement=iel, islocal=math%yes, &
                                 ans=nptrs, tsize=nns)
      CALL mesh%GetNodeCoord(nodeCoord=xij(1:3, 1:nns), nrow=mrow, &
                             ncol=mcol, globalNode=nptrs(1:nns), &
                             islocal=math%no)
    END IF
    ans = ans .AND. nrow .EQ. 2 .AND. ncol .EQ. mcol .AND. &
          ALL(ABS(val(1, 1:ncol) - (xij(1, 1:ncol) + xij(2, 1:ncol))) &
              .LT. tol) .AND. ALL(ABS(val(2, 1:ncol) - 3.0_DFP) .LT. tol)
  END DO iel_loop
END FUNCTION CheckValues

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
