!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Set a space-time scalar field of order 2 by a user function
!
! v has order 2 Lagrange in space (15 DOFs on square_3x2.h5) and two
! time components. SetByFunction evaluates the function
! f(x, y, t) = 1 + x**2 + x y + 3 t at the interpolation points of every
! element, so the DOFs on the edges and in the cells are set too.
!
! Each time component must be equal to the scalar field w on the same
! FEDOF, set by the same function at the same time.

PROGRAM main
USE BaseType, ONLY: InterfaceScalarSubroutine
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: TypeFEVariableOpt
USE BaseType, ONLY: TypeQuadratureOpt
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE ScalarField_Class, ONLY: ScalarField_
USE STScalarField_Class, ONLY: STScalarField_
USE Test_Method, ONLY: OK
USE TimeFEDOF_Class, ONLY: TimeFEDOF_
USE UserFunction_Class, ONLY: UserFunction_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFileName = "STScalarField_test.toml"
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
TYPE(FEDomain_) :: dom
TYPE(FEDOF_), TARGET :: fedof, geofedof, fedof2
TYPE(TimeFEDOF_), TARGET :: timefedof
TYPE(STScalarField_) :: u, v
TYPE(ScalarField_) :: w
TYPE(UserFunction_) :: func
PROCEDURE(InterfaceScalarSubroutine), POINTER :: procptr
REAL(DFP) :: found(15), want(15)
REAL(DFP), PARAMETER :: times(2) = [0.5_DFP, 2.0_DFP]
INTEGER(I4B) :: ii, tsize

CALL e%SetQuietMode(math%yes)
CALL func%Initiate(NAME="func", returnType=TypeFEVariableOpt%scalar, &
                   argType=TypeFEVariableOpt%space, numArgs=4, &
                   numReturns=1)
procptr => quadFunc
CALL func%SetScalarFunctionPointer(func=procptr)

CALL dom%ImportFromToml(filename=tomlFileName, tomlName="domain")
CALL u%ImportFromToml(tomlName="u", filename=tomlFileName, &
                      fedof=fedof, geofedof=geofedof, &
                      timefedof=timefedof, dom=dom)
CALL fedof2%Initiate(order=2, dom=dom, baseContinuity="H1", &
                     baseInterpolation="Lagrange", &
                     ipType=TypeQuadratureOpt%equidistance)
CALL v%Initiate(NAME="v", engine="NATIVE_SERIAL", fedof=fedof2, &
                geofedof=geofedof, timefedof=timefedof)
CALL w%Initiate(NAME="w", engine="NATIVE_SERIAL", fedof=fedof2, &
                geofedof=geofedof)

! Test 1: 15 DOFs in space, two in time
CALL OK(v%SIZE() .EQ. 30, "size of v")

! Test 2: each time component is the scalar field at that time
BLOCK
  CALL v%Set(VALUE=-1.0_DFP)
  CALL v%SetByFunction(func=func, times=times)
  DO ii = 1, 2
    CALL v%Get(VALUE=found, tsize=tsize, timeCompo=ii)
    CALL w%Set(VALUE=-2.0_DFP)
    CALL w%SetByFunction(func=func, times=times(ii))
    CALL w%Get(VALUE=want, tsize=tsize)
    CALL OK(ALL(ABS(found - want) .LT. tol), "order 2: time component")
    CALL OK(MINVAL(found) .GT. 0.0_DFP, "order 2: all DOFs are set")
  END DO
END BLOCK

CALL w%DEALLOCATE()
CALL v%DEALLOCATE()
CALL u%DEALLOCATE()
CALL timefedof%DEALLOCATE()
CALL fedof2%DEALLOCATE()
CALL fedof%DEALLOCATE()
CALL geofedof%DEALLOCATE()
CALL dom%DEALLOCATE()

CONTAINS

SUBROUTINE quadFunc(args, nargs, ans)
  REAL(DFP), INTENT(IN) :: args(:)
  INTEGER(I4B), INTENT(IN) :: nargs
  REAL(DFP), INTENT(INOUT) :: ans
  ans = 1.0_DFP + args(1)**2 + args(1) * args(2) + 3.0_DFP * args(4)
END SUBROUTINE quadFunc

END PROGRAM main
