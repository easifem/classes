!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Body source and user function with an inactive element
!
! The mesh square_3x2.h5 is [0, 10] x [0, 10] with two Quadrangle4
! elements and six nodes. Local element 1 is deactivated after the field
! is made. Two nodes belong to this element only.
!
! ApplyBodySource and SetByFunction with f = 1 use only the active
! element. Its area is 50, so each of its four nodes gets 12.5 of the
! body source, and half of it at each of the
! two time nodes.
! The two other nodes keep their values.

PROGRAM main
USE AbstractMesh_Class, ONLY: AbstractMesh_
USE BaseType, ONLY: InterfaceScalarSubroutine
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: TypeFEVariableOpt
USE ElemData_Class, ONLY: Elemdata_
USE ElemData_Class, ONLY: Elemdata_Set
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE STScalarField_Class, ONLY: STScalarField_
USE Test_Method, ONLY: OK
USE TimeFEDOF_Class, ONLY: TimeFEDOF_
USE UserFunction_Class, ONLY: UserFunction_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFileName = "STScalarField_test.toml"
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
TYPE(FEDomain_) :: dom
TYPE(FEDOF_), TARGET :: fedof, geofedof
TYPE(TimeFEDOF_), TARGET :: timefedof
TYPE(STScalarField_) :: u
REAL(DFP) :: found(12)
INTEGER(I4B) :: tsize
TYPE(UserFunction_) :: func
PROCEDURE(InterfaceScalarSubroutine), POINTER :: procptr
CLASS(AbstractMesh_), POINTER :: meshptr
TYPE(Elemdata_), POINTER :: elemptr

CALL e%SetQuietMode(math%yes)
CALL func%Initiate(NAME="func", returnType=TypeFEVariableOpt%scalar, &
                   argType=TypeFEVariableOpt%space, numArgs=4, &
                   numReturns=1)
procptr => oneFunc
CALL func%SetScalarFunctionPointer(func=procptr)

CALL dom%ImportFromToml(filename=tomlFileName, tomlName="domain")
CALL u%ImportFromToml(tomlName="u", filename=tomlFileName, &
                      fedof=fedof, geofedof=geofedof, &
                      timefedof=timefedof, dom=dom)
meshptr => dom%GetMeshPointer()
elemptr => meshptr%GetElemDataPointer(globalElement=1, islocal=math%yes)
CALL Elemdata_Set(obj=elemptr, isActive=math%no)
NULLIFY (elemptr, meshptr)

! Test 1: the body source of the active element only
BLOCK
  CALL u%Set(VALUE=0.0_DFP)
  CALL u%ApplyBodySource(bodySource=func, scale=1.0_DFP, &
                         times=[0.0_DFP, 1.0_DFP])
  CALL u%Get(VALUE=found, tsize=tsize, timeCompo=1)
  CALL OK(COUNT(ABS(found(1:6)) .LT. tol) .EQ. 2, &
          "body source: two nodes are not changed")
  CALL OK(COUNT(ABS(found(1:6) - 6.25_DFP) .LT. tol) .EQ. 4, &
          "body source: the nodes of the active element")
END BLOCK

! Test 2: a function sets only the DOFs of the active element
BLOCK
  CALL u%Set(VALUE=-1.0_DFP)
  CALL u%SetByFunction(func=func)
  CALL u%Get(VALUE=found, tsize=tsize, timeCompo=1)
  CALL OK(COUNT(ABS(found(1:6) + 1.0_DFP) .LT. tol) .EQ. 2, &
          "function: two nodes are not changed")
  CALL OK(COUNT(ABS(found(1:6) - 1.0_DFP) .LT. tol) .EQ. 4, &
          "function: the nodes of the active element")
END BLOCK

CALL u%DEALLOCATE()
CALL timefedof%DEALLOCATE()
CALL fedof%DEALLOCATE()
CALL geofedof%DEALLOCATE()
CALL dom%DEALLOCATE()

CONTAINS

SUBROUTINE oneFunc(args, nargs, ans)
  REAL(DFP), INTENT(IN) :: args(:)
  INTEGER(I4B), INTENT(IN) :: nargs
  REAL(DFP), INTENT(INOUT) :: ans
  ans = 1.0_DFP
END SUBROUTINE oneFunc

END PROGRAM main
