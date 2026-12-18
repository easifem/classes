!> author: Shion Shimizu
! date: 2026-12-18
! summary: Insert passes nsd coordinate rows to a space-time function
!
! In a 2D mesh a space-time function takes the arguments (x, y, t), so
! numArgs = nsd + 1 = 3. The function here is f(x, y, t) = t.
!
! Insert(func, globalElement) at the nodes and
! Insert(quadField, func, globalElement) at the quadrature points must
! pass only nsd = 2 coordinate rows. Before the fix they passed 3 rows,
! so z = 0 overwrote t and every value was 0.

PROGRAM main
USE AbstractMesh_Class, ONLY: AbstractMesh_
USE BaseType, ONLY: FEVariable_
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

CHARACTER(*), PARAMETER :: tomlFileName = "AbstractMeshField_test.toml"
INTEGER(I4B), PARAMETER :: nsd = 2
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), PARAMETER :: t = 2.5_DFP

TYPE(FEDomain_) :: dom
TYPE(FEDOF_) :: fedof, geofedof
TYPE(ScalarField_) :: u
TYPE(MeshField_) :: quadField, nodal, atquad
TYPE(UserFunction_) :: func
PROCEDURE(InterfaceScalarSubroutine), POINTER :: fptr => NULL()
CLASS(AbstractMesh_), POINTER :: mesh
INTEGER(I4B) :: telements, iel

CALL e%SetQuietMode(math%yes)

CALL dom%ImportFromToml(fileName=tomlFileName, tomlName="domain")
CALL u%ImportFromToml(fedof=fedof, geofedof=geofedof, dom=dom, &
                      fileName=tomlFileName, tomlName="u")
mesh => dom%GetMeshPointer()
telements = mesh%GetTotalElements()

CALL InitiateQuadraturePoints(obj=quadField, fedof=fedof, mesh=mesh, &
                              geofedof=geofedof, &
                              engine=engineopt%native_serial)

CALL func%Initiate(name="func", returnType=fevaropt%scalar, &
                   argType=fevaropt%spaceTime, numArgs=nsd + 1)
fptr => TimeOnly
CALL func%SetScalarFunctionPointer(func=fptr)

! Test 1: Insert(func, globalElement) at the nodes
CALL nodal%Initiate(mesh=mesh, func=func, name="nodal", &
                    engine=engineopt%native_serial, nnt=1)
DO iel = 1, telements
  CALL nodal%Insert(func=func, globalElement=iel, islocal=math%yes, &
                    times=[t])
END DO
CALL OK(AllEqualT(nodal), "Insert(func, globalElement): f = t")

! Test 2: Insert(quadField, func, globalElement) at the quadrature points
CALL atquad%Initiate(quadField=quadField, func=func, name="atquad", &
                     engine=engineopt%native_serial, nnt=1)
DO iel = 1, telements
  CALL atquad%Insert(quadField=quadField, func=func, globalElement=iel, &
                     islocal=math%yes, times=[t])
END DO
CALL OK(AllEqualT(atquad), "Insert(quadField, func, globalElement): f = t")

NULLIFY (mesh)
CALL nodal%DEALLOCATE()
CALL atquad%DEALLOCATE()
CALL quadField%DEALLOCATE()
CALL func%DEALLOCATE()
CALL u%DEALLOCATE()
CALL fedof%DEALLOCATE()
CALL geofedof%DEALLOCATE()
CALL dom%DEALLOCATE()

CONTAINS

! f(x, y, t) = t
SUBROUTINE TimeOnly(args, nargs, ans)
  REAL(DFP), INTENT(IN) :: args(:)
  INTEGER(I4B), INTENT(IN) :: nargs
  REAL(DFP), INTENT(INOUT) :: ans
  ans = args(nsd + 1)
END SUBROUTINE TimeOnly

! Every value of every element equals t
FUNCTION AllEqualT(field) RESULT(ans)
  TYPE(MeshField_), INTENT(INOUT) :: field
  LOGICAL(LGT) :: ans
  TYPE(FEVariable_) :: found
  INTEGER(I4B) :: jj

  ans = .TRUE.
  DO jj = 1, telements
    CALL field%Get(globalElement=jj, islocal=math%yes, fevar=found)
    ans = ans .AND. (found%len .GT. 0)
    IF (found%len .GT. 0) ans = ans .AND. &
      ALL(ABS(found%val(1:found%len) - t) .LT. tol)
  END DO
END FUNCTION AllEqualT

END PROGRAM main
