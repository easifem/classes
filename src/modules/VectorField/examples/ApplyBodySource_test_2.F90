!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Body source and user function with an inactive element
!
! The mesh square_3x2.h5 is [0, 10] x [0, 10] with two Quadrangle4
! elements and six nodes. Local element 1 is deactivated after the field
! is made. Two nodes belong to this element only.
!
! ApplyBodySource and SetByFunction with f = (1, 2) use only the active
! element. Its area is 50, so each of its four nodes gets (12.5, 25) of
! the body source. The two other nodes keep their values.

PROGRAM main
USE AbstractMesh_Class, ONLY: AbstractMesh_
USE BaseType, ONLY: InterfaceVectorSubroutine
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: TypeFEVariableOpt
USE ElemData_Class, ONLY: Elemdata_
USE ElemData_Class, ONLY: Elemdata_Set
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE UserFunction_Class, ONLY: UserFunction_
USE VectorField_Class, ONLY: VectorField_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFileName = "VectorField_test.toml"
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
TYPE(FEDomain_) :: dom
TYPE(FEDOF_), TARGET :: fedof, geofedof
TYPE(VectorField_) :: u
REAL(DFP) :: found(12)
INTEGER(I4B) :: tsize
TYPE(UserFunction_) :: func
PROCEDURE(InterfaceVectorSubroutine), POINTER :: procptr
CLASS(AbstractMesh_), POINTER :: meshptr
TYPE(Elemdata_), POINTER :: elemptr

CALL e%SetQuietMode(math%yes)
CALL func%Initiate(NAME="func", returnType=TypeFEVariableOpt%vector, &
                   argType=TypeFEVariableOpt%space, numArgs=4, &
                   numReturns=2)
procptr => vecFunc
CALL func%SetVectorFunctionPointer(func=procptr)

CALL dom%ImportFromToml(filename=tomlFileName, tomlName="domain")
CALL u%ImportFromToml(fedof=fedof, geofedof=geofedof, dom=dom, &
                      filename=tomlFileName, tomlName="u")
meshptr => dom%GetMeshPointer()
elemptr => meshptr%GetElemDataPointer(globalElement=1, islocal=math%yes)
CALL Elemdata_Set(obj=elemptr, isActive=math%no)
NULLIFY (elemptr, meshptr)

! Test 1: the body source of the active element only
BLOCK
  CALL u%Set(VALUE=0.0_DFP)
  CALL u%ApplyBodySource(bodySource=func, scale=1.0_DFP)
  CALL u%Get(VALUE=found, tsize=tsize, spaceCompo=1)
  CALL OK(COUNT(ABS(found(1:6)) .LT. tol) .EQ. 2, &
          "body source: two nodes are not changed")
  CALL OK(COUNT(ABS(found(1:6) - 12.5_DFP) .LT. tol) .EQ. 4, &
          "body source: x of the active element")
  CALL u%Get(VALUE=found, tsize=tsize, spaceCompo=2)
  CALL OK(COUNT(ABS(found(1:6) - 25.0_DFP) .LT. tol) .EQ. 4, &
          "body source: y of the active element")
END BLOCK

! Test 2: a function sets only the DOFs of the active element
BLOCK
  CALL u%Set(VALUE=-1.0_DFP)
  CALL u%SetByFunction(func=func)
  CALL u%Get(VALUE=found, tsize=tsize, spaceCompo=2)
  CALL OK(COUNT(ABS(found(1:6) + 1.0_DFP) .LT. tol) .EQ. 2, &
          "function: two nodes are not changed")
  CALL OK(COUNT(ABS(found(1:6) - 2.0_DFP) .LT. tol) .EQ. 4, &
          "function: the nodes of the active element")
END BLOCK

CALL u%DEALLOCATE()
CALL fedof%DEALLOCATE()
CALL geofedof%DEALLOCATE()
CALL dom%DEALLOCATE()

CONTAINS

SUBROUTINE vecFunc(args, nargs, ans, nrow)
  REAL(DFP), INTENT(IN) :: args(:)
  INTEGER(I4B), INTENT(IN) :: nargs
  REAL(DFP), INTENT(INOUT) :: ans(:)
  INTEGER(I4B), INTENT(OUT) :: nrow
  nrow = 2
  ans(1) = 1.0_DFP
  ans(2) = 2.0_DFP
END SUBROUTINE vecFunc

END PROGRAM main
