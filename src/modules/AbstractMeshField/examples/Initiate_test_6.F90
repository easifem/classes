!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: Initiate a mesh field at quadrature points from a material
!
! Initiate(quadField, material, name, engine) takes the user function
! of the property `name` from the material, and defines the data at
! the quadrature points stored in quadField. Insert(quadField, func,
! globalElement, islocal) then fills one element.
! Here the property is f(x, y) = x + y.
!
! AbstractMaterial_ is abstract, so the test uses an empty child type.

PROGRAM main
USE AbstractMaterial_Class, ONLY: AbstractMaterial_
USE AbstractMaterial_Class, ONLY: AbstractMaterialInitiate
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
USE Test_Method, ONLY: OK
USE UserFunction_Class, ONLY: UserFunction_
IMPLICIT NONE

TYPE, EXTENDS(AbstractMaterial_) :: TestMaterial_
END TYPE TestMaterial_

CHARACTER(*), PARAMETER :: tomlFileName = "AbstractMeshField_test.toml"
INTEGER(I4B), PARAMETER :: nsd = 2
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

TYPE(FEDomain_) :: dom
TYPE(FEDOF_) :: fedof, geofedof
TYPE(ScalarField_) :: u
TYPE(MeshField_) :: quadField, obj
TYPE(TestMaterial_) :: material
TYPE(UserFunction_), POINTER :: func
PROCEDURE(InterfaceScalarSubroutine), POINTER :: fptr => NULL()
CLASS(AbstractMesh_), POINTER :: mesh
INTEGER(I4B) :: telements

CALL e%SetQuietMode(math%yes)

CALL dom%ImportFromToml(fileName=tomlFileName, tomlName="domain")
CALL u%ImportFromToml(fedof=fedof, geofedof=geofedof, dom=dom, &
                      fileName=tomlFileName, tomlName="u")
mesh => dom%GetMeshPointer()
telements = mesh%GetTotalElements()

CALL InitiateQuadraturePoints(obj=quadField, fedof=fedof, mesh=mesh, &
                              geofedof=geofedof, &
                              engine=engineopt%native_serial)

! material with one property, f = x + y
CALL AbstractMaterialInitiate(material, name="steel")
CALL material%AddMaterial(name="f")
func => material%GetMaterialPointer("f")
CALL func%Initiate(name="f", returnType=fevaropt%scalar, &
                   argType=fevaropt%space, numArgs=nsd)
fptr => SumXY
CALL func%SetScalarFunctionPointer(func=fptr)

CALL obj%Initiate(quadField=quadField, material=material, name="f", &
                  engine=engineopt%native_serial)

! Test 1: options of the new field
BLOCK
  CALL OK(obj%IsInitiated(), "IsInitiated")
  CALL OK(obj%GetDefineOn() .EQ. fevaropt%quadrature, "GetDefineOn")
  CALL OK(obj%GetVarType() .EQ. fevaropt%space, "GetVarType")
  CALL OK(obj%GetMaxNNE() .EQ. quadField%GetMaxNNE(), "GetMaxNNE")
END BLOCK

! Test 2: values at the quadrature points are x + y
BLOCK
  REAL(DFP), ALLOCATABLE :: xij(:, :), found(:)
  INTEGER(I4B) :: iel, nrow, ncol, tsize
  LOGICAL(LGT) :: isok

  DO iel = 1, telements
    CALL obj%Insert(quadField=quadField, func=func, globalElement=iel, &
                    islocal=math%yes)
  END DO

  ALLOCATE (xij(3, quadField%GetMaxNNE()), found(quadField%GetMaxNNE()))
  isok = .TRUE.
  DO iel = 1, telements
    CALL quadField%GetSpaceVectorField_(globalElement=iel, ans=xij, &
                                        nrow=nrow, ncol=ncol, &
                                        islocal=math%yes)
    CALL obj%GetSpaceScalarField_(globalElement=iel, ans=found, &
                                  tsize=tsize, islocal=math%yes)
    isok = isok .AND. (tsize .EQ. ncol)
    isok = isok .AND. ALL(ABS(found(1:tsize) - &
                              (xij(1, 1:ncol) + xij(2, 1:ncol))) .LT. tol)
  END DO
  CALL OK(isok, "values at quadrature points")
END BLOCK

func => NULL()
NULLIFY (mesh)
CALL obj%DEALLOCATE()
CALL quadField%DEALLOCATE()
CALL material%DEALLOCATE()
CALL u%DEALLOCATE()
CALL fedof%DEALLOCATE()
CALL geofedof%DEALLOCATE()
CALL dom%DEALLOCATE()

CONTAINS

SUBROUTINE SumXY(args, nargs, ans)
  REAL(DFP), INTENT(IN) :: args(:)
  INTEGER(I4B), INTENT(IN) :: nargs
  REAL(DFP), INTENT(INOUT) :: ans
  ans = args(1) + args(2)
END SUBROUTINE SumXY

END PROGRAM main
