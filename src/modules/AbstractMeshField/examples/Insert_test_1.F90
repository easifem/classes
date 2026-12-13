!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: Insert values at quadrature points by user functions of materials
!
! Insert(quadField, medium, func) evaluates func(m)%ptr at the
! quadrature points of the elements whose material is m.
!
! Here element 1 has material 2 and all other elements have material 1.
! func(1) = x + y and func(2) = 2 (x + y).

PROGRAM main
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
USE UserFunction_Class, ONLY: UserFunctionPointer_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFileName = "AbstractMeshField_test.toml"
INTEGER(I4B), PARAMETER :: nsd = 2, medium = 1
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

TYPE(FEDomain_) :: dom
TYPE(FEDOF_) :: fedof, geofedof
TYPE(ScalarField_) :: u
TYPE(MeshField_) :: quadField, obj
TYPE(UserFunction_), TARGET :: f1, f2
TYPE(UserFunctionPointer_) :: func(2)
PROCEDURE(InterfaceScalarSubroutine), POINTER :: fptr => NULL()
CLASS(AbstractMesh_), POINTER :: mesh
INTEGER(I4B) :: telements

CALL e%SetQuietMode(math%yes)

CALL dom%ImportFromToml(fileName=tomlFileName, tomlName="domain")
CALL u%ImportFromToml(fedof=fedof, geofedof=geofedof, dom=dom, &
                      fileName=tomlFileName, tomlName="u")
mesh => dom%GetMeshPointer()
telements = mesh%GetTotalElements()

! material 1 in all elements, material 2 in element 1
CALL mesh%SetMaterial(medium=medium, material=1)
CALL mesh%SetMaterial(medium=medium, material=2, globalElement=1, &
                      islocal=math%yes)

CALL InitiateQuadraturePoints(obj=quadField, fedof=fedof, mesh=mesh, &
                              geofedof=geofedof, &
                              engine=engineopt%native_serial)

CALL f1%Initiate(name="f1", returnType=fevaropt%scalar, &
                 argType=fevaropt%space, numArgs=nsd)
fptr => SumXY
CALL f1%SetScalarFunctionPointer(func=fptr)

CALL f2%Initiate(name="f2", returnType=fevaropt%scalar, &
                 argType=fevaropt%space, numArgs=nsd)
fptr => TwiceSumXY
CALL f2%SetScalarFunctionPointer(func=fptr)

func(1)%ptr => f1
func(2)%ptr => f2

CALL obj%Initiate(quadField=quadField, func=f1, name="f", &
                  engine=engineopt%native_serial)

! Test 1: each element uses the function of its material
BLOCK
  REAL(DFP), ALLOCATABLE :: xij(:, :), found(:)
  REAL(DFP) :: scale
  INTEGER(I4B) :: iel, nrow, ncol, tsize
  LOGICAL(LGT) :: isok

  CALL obj%Insert(quadField=quadField, medium=medium, func=func)

  ALLOCATE (xij(3, quadField%GetMaxNNE()), found(quadField%GetMaxNNE()))
  isok = .TRUE.
  DO iel = 1, telements
    scale = 1.0_DFP
    IF (iel .EQ. 1) scale = 2.0_DFP
    CALL quadField%GetSpaceVectorField_(globalElement=iel, ans=xij, &
                                        nrow=nrow, ncol=ncol, &
                                        islocal=math%yes)
    CALL obj%GetSpaceScalarField_(globalElement=iel, ans=found, &
                                  tsize=tsize, islocal=math%yes)
    isok = isok .AND. (tsize .EQ. ncol)
    isok = isok .AND. ALL(ABS(found(1:tsize) - scale * &
                              (xij(1, 1:ncol) + xij(2, 1:ncol))) .LT. tol)
  END DO
  CALL OK(isok, "Insert(quadField, medium, func)")
END BLOCK

func(1)%ptr => NULL()
func(2)%ptr => NULL()
NULLIFY (mesh)
CALL obj%DEALLOCATE()
CALL quadField%DEALLOCATE()
CALL f1%DEALLOCATE()
CALL f2%DEALLOCATE()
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

SUBROUTINE TwiceSumXY(args, nargs, ans)
  REAL(DFP), INTENT(IN) :: args(:)
  INTEGER(I4B), INTENT(IN) :: nargs
  REAL(DFP), INTENT(INOUT) :: ans
  ans = 2.0_DFP * (args(1) + args(2))
END SUBROUTINE TwiceSumXY

END PROGRAM main
