! Initiate_test_8: scalar field for one material property (rank scalar)
! - quadrature field: block [1] in the elements of the constant material
!   1, [nips] in those of material 2 (a = x + y); Set fills them
! - Get_ gives a constant FEVariable for material 1 (one value) and a
!   space FEVariable with the values at the points for material 2
! - nodal field: [1] for material 1, [nns] for material 2, values x + y
!   at the nodes

PROGRAM main
USE AbstractMaterial_Class, ONLY: AbstractMaterial_
USE AbstractMaterial_Class, ONLY: AbstractMaterialInitiate
USE AbstractMaterial_Class, ONLY: AbstractMaterialPointer_
USE AbstractMesh_Class, ONLY: AbstractMesh_
USE BaseType, ONLY: FEVariable_
USE BaseType, ONLY: fevaropt => TypeFEVariableOpt
USE BaseType, ONLY: InterfaceScalarSubroutine
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: TypeFEVariableScalar
USE BaseType, ONLY: TypeFEVariableSpace
USE EngineOpt_Class, ONLY: engineopt => TypeEngineOpt
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE FEDomain_Class, ONLY: FEDomain_
USE FEVariable_Method, ONLY: NodalVariable
USE FEVariable_Method, ONLY: QuadratureVariable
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
INTEGER(I4B), PARAMETER :: nsd = 2, medium = 1, maxcol = 16
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

TYPE(FEDomain_) :: dom
TYPE(FEDOF_) :: fedof, geofedof
TYPE(ScalarField_) :: u
TYPE(MeshField_) :: quadField, obj
TYPE(TestMaterial_), TARGET :: mat1, mat2
TYPE(AbstractMaterialPointer_) :: material(2)
TYPE(String) :: propNames(1)
TYPE(FEVariable_) :: fevar
CLASS(AbstractMesh_), POINTER :: mesh
INTEGER(I4B) :: telements
LOGICAL(LGT) :: isok

CALL Setup()

CALL obj%Initiate(name="a", mesh=mesh, medium=medium, &
                  material=material, propNames=propNames, &
                  defineOn=fevaropt%quadrature, &
                  engine=engineopt%native_serial, quadField=quadField, &
                  rank=fevaropt%scalar)
CALL OK(obj%GetRank() .EQ. fevaropt%scalar .AND. &
        obj%GetDefineOn() .EQ. fevaropt%quadrature, "quadrature: rank")
isok = CheckShapes(isQuad=math%yes)
CALL OK(isok, "quadrature: [1] for material 1, [nips] for 2")

CALL obj%Set(medium=medium, material=material, propNames=propNames, &
             quadField=quadField)
fevar = QuadratureVariable(tsize=maxcol, rank=TypeFEVariableScalar, &
                           vartype=TypeFEVariableSpace)
isok = CheckValues(isQuad=math%yes)
CALL OK(isok, "quadrature: Get_ constant 1 for material 1, x + y "// &
        "at the points for 2")
CALL obj%DEALLOCATE()

CALL obj%Initiate(name="a", mesh=mesh, medium=medium, &
                  material=material, propNames=propNames, &
                  defineOn=fevaropt%nodal, engine=engineopt%native_serial, &
                  rank=fevaropt%scalar)
isok = CheckShapes(isQuad=math%no)
CALL OK(isok, "nodal: [1] for material 1, [nns] for 2")

CALL obj%Set(medium=medium, material=material, propNames=propNames)
fevar = NodalVariable(tsize=maxcol, rank=TypeFEVariableScalar, &
                      vartype=TypeFEVariableSpace)
isok = CheckValues(isQuad=math%no)
CALL OK(isok, "nodal: Get_ constant 1 for material 1, x + y at the "// &
        "nodes for 2")

CONTAINS

!----------------------------------------------------------------------------
!                                                                CheckShapes
!----------------------------------------------------------------------------

!> Block shape of every element: [1] for material 1, [nips] or [nns] for
! material 2

FUNCTION CheckShapes(isQuad) RESULT(ans)
  LOGICAL(LGT), INTENT(IN) :: isQuad
  LOGICAL(LGT) :: ans
  INTEGER(I4B) :: iel, sh(4), tsize, want

  ans = telements .GT. 1
  DO iel = 1, telements
    CALL obj%GetShape(globalElement=iel, islocal=math%yes, ans=sh, &
                      tsize=tsize)
    want = 1
    IF (MOD(iel, 2) .EQ. 0) want = Columns(iel, isQuad)
    ans = ans .AND. tsize .EQ. 1 .AND. sh(1) .EQ. want
  END DO
END FUNCTION CheckShapes

!----------------------------------------------------------------------------
!                                                                CheckValues
!----------------------------------------------------------------------------

!> Get_ of every element: a constant 1 for material 1, x + y at the
! points (or nodes) with varType space for material 2

FUNCTION CheckValues(isQuad) RESULT(ans)
  LOGICAL(LGT), INTENT(IN) :: isQuad
  LOGICAL(LGT) :: ans
  INTEGER(I4B) :: iel, ncol
  REAL(DFP) :: xij(3, maxcol)

  ans = telements .GT. 1
  iel_loop: DO iel = 1, telements
    CALL obj%Get_(globalElement=iel, islocal=math%yes, fevar=fevar)
    IF (MOD(iel, 2) .EQ. 1) THEN
      ans = ans .AND. fevar%len .EQ. 1 .AND. &
            fevar%varType .EQ. fevaropt%constant .AND. &
            ABS(fevar%val(1) - 1.0_DFP) .LT. tol
      CYCLE iel_loop
    END IF
    CALL Points(iel, isQuad, xij, ncol)
    ans = ans .AND. fevar%len .EQ. ncol .AND. ncol .GT. 1 .AND. &
          fevar%varType .EQ. fevaropt%space .AND. &
          ALL(ABS(fevar%val(1:ncol) - (xij(1, 1:ncol) + xij(2, 1:ncol))) &
              .LT. tol)
  END DO iel_loop
END FUNCTION CheckValues

!----------------------------------------------------------------------------
!                                                                    Columns
!----------------------------------------------------------------------------

!> Number of quadrature points or of nodes of an element

FUNCTION Columns(iel, isQuad) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: iel
  LOGICAL(LGT), INTENT(IN) :: isQuad
  INTEGER(I4B) :: ans
  REAL(DFP) :: xij(3, maxcol)

  CALL Points(iel, isQuad, xij, ans)
END FUNCTION Columns

!----------------------------------------------------------------------------
!                                                                     Points
!----------------------------------------------------------------------------

!> Coordinates of the quadrature points or of the nodes of an element

SUBROUTINE Points(iel, isQuad, xij, ncol)
  INTEGER(I4B), INTENT(IN) :: iel
  LOGICAL(LGT), INTENT(IN) :: isQuad
  REAL(DFP), INTENT(INOUT) :: xij(:, :)
  INTEGER(I4B), INTENT(OUT) :: ncol
  INTEGER(I4B) :: mrow, nptrs(maxcol), nns

  xij = 0.0_DFP
  IF (isQuad) THEN
    CALL quadField%GetSpaceVectorField_(globalElement=iel, ans=xij, &
                                        nrow=mrow, ncol=ncol, &
                                        islocal=math%yes)
  ELSE
    CALL mesh%GetConnectivity_(globalElement=iel, islocal=math%yes, &
                               ans=nptrs, tsize=nns)
    CALL mesh%GetNodeCoord(nodeCoord=xij(1:3, 1:nns), nrow=mrow, &
                           ncol=ncol, globalNode=nptrs(1:nns), &
                           islocal=math%no)
  END IF
END SUBROUTINE Points

!----------------------------------------------------------------------------
!                                                                      Setup
!----------------------------------------------------------------------------

!> Mesh and quadrature points; material 1 (a = 1, constant) in the odd
! elements, material 2 (a = x + y) in the even elements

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
  CALL AddSumXY(mat2, "a")
  material(1)%ptr => mat1
  material(2)%ptr => mat2
  propNames(1) = "a"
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
