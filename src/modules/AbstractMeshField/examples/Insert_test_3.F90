!> author: Shion Shimizu
! date: 2026-12-18
! summary: Insert and Set pass (x, y, z) to a space-time function
!
! By the easifem convention a space-time function takes (x, y, z, t),
! also in 2D, so numArgs = 4. The function here is
! f(x, y, z, t) = z + t. In the 2D mesh z = 0, so every value is t.
!
! The test uses Insert(func), Insert(func, globalElement),
! Insert(quadField, func, globalElement), Set(func) and
! Set(func, globalElement). Before the fix Insert(func), Set(func) and
! Set(func, globalElement) passed only nsd = 2 rows: t went to args(3)
! as well, and the value was 2t.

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
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), PARAMETER :: t1 = 2.5_DFP, t2 = 4.0_DFP, t3 = 6.0_DFP

TYPE(FEDomain_) :: dom
TYPE(FEDOF_) :: fedof, geofedof
TYPE(ScalarField_) :: u
TYPE(MeshField_) :: quadField, nodal, nodal2, atquad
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
                   argType=fevaropt%spaceTime, numArgs=4)
fptr => ZPlusT
CALL func%SetScalarFunctionPointer(func=fptr)

! Test 1: Insert(func) at the nodes of all elements
CALL nodal%Initiate(mesh=mesh, func=func, name="nodal", &
                    engine=engineopt%native_serial, nnt=1)
CALL nodal%Insert(func=func, times=[t1])
CALL OK(AllEqual(nodal, t1), "Insert(func)")

! Test 2: Set(func) of all elements
CALL nodal%Set(func=func, times=[t2])
CALL OK(AllEqual(nodal, t2), "Set(func)")

! Test 3: Set(func, globalElement) of each element
DO iel = 1, telements
  CALL nodal%Set(func=func, globalElement=iel, islocal=math%yes, &
                 times=[t3])
END DO
CALL OK(AllEqual(nodal, t3), "Set(func, globalElement)")

! Test 4: Insert(func, globalElement) at the nodes
CALL nodal2%Initiate(mesh=mesh, func=func, name="nodal2", &
                     engine=engineopt%native_serial, nnt=1)
DO iel = 1, telements
  CALL nodal2%Insert(func=func, globalElement=iel, islocal=math%yes, &
                     times=[t1])
END DO
CALL OK(AllEqual(nodal2, t1), "Insert(func, globalElement)")

! Test 5: Insert(quadField, func, globalElement) at the quadrature points
CALL atquad%Initiate(quadField=quadField, func=func, name="atquad", &
                     engine=engineopt%native_serial, nnt=1)
DO iel = 1, telements
  CALL atquad%Insert(quadField=quadField, func=func, globalElement=iel, &
                     islocal=math%yes, times=[t1])
END DO
CALL OK(AllEqual(atquad, t1), "Insert(quadField, func, globalElement)")

NULLIFY (mesh)
CALL nodal%DEALLOCATE()
CALL nodal2%DEALLOCATE()
CALL atquad%DEALLOCATE()
CALL quadField%DEALLOCATE()
CALL func%DEALLOCATE()
CALL u%DEALLOCATE()
CALL fedof%DEALLOCATE()
CALL geofedof%DEALLOCATE()
CALL dom%DEALLOCATE()

CONTAINS

! f(x, y, z, t) = z + t
SUBROUTINE ZPlusT(args, nargs, ans)
  REAL(DFP), INTENT(IN) :: args(:)
  INTEGER(I4B), INTENT(IN) :: nargs
  REAL(DFP), INTENT(INOUT) :: ans
  ans = args(3) + args(4)
END SUBROUTINE ZPlusT

! Every value of every element equals t
FUNCTION AllEqual(field, t) RESULT(ans)
  TYPE(MeshField_), INTENT(INOUT) :: field
  REAL(DFP), INTENT(IN) :: t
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
END FUNCTION AllEqual

END PROGRAM main
