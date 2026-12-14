!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: GetTimeDOFValue (space-time function) of OneDimLagrangeFE_
!
! A quadratic Lagrange time element on t = [1, 3] samples the
! space-time function u(x, y, z, t) = t + x at the fixed point
! x = (0.5, 0, 0). The time nodes are 1, 3 and 2, so the DOFs are
! [1.5, 3.5, 2.5]. With onlyFaceBubble true only 2.5 is returned.

PROGRAM main
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: InterfaceScalarSubroutine
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: TypeFEVariableOpt
USE BaseType, ONLY: TypeInterpolationOpt
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE OneDimLagrangeFE_Class, ONLY: OneDimLagrangeFE_
USE Test_Method, ONLY: OK
USE UserFunction_Class, ONLY: UserFunction_
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), PARAMETER :: x(3) = [0.5_DFP, 0.0_DFP, 0.0_DFP]
TYPE(OneDimLagrangeFE_) :: obj
TYPE(ElemShapeData_) :: shapes
TYPE(QuadraturePoint_) :: quad
TYPE(UserFunction_) :: func
PROCEDURE(InterfaceScalarSubroutine), POINTER :: funcPtr
REAL(DFP) :: ans(3), massMat(3, 3), samples(10)
INTEGER(I4B) :: ipiv(3), tsize

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(baseContinuity="H1", baseInterpolation="Lagrange", &
                  ipType=TypeInterpolationOpt%Equidistance, order=2_I4B, &
                  quadratureIsOrder=.TRUE., quadratureOrder=6_I4B)
CALL obj%GetQuadraturePoints(quad)
CALL obj%GetLocalElemShapeData(elemsd=shapes, quad=quad)

CALL func%Initiate(NAME="t_plus_x", returnType=TypeFEVariableOpt%scalar, &
                   argType=TypeFEVariableOpt%spaceTime, numArgs=4_I4B, &
                   numReturns=1_I4B)
funcPtr => TPlusX
CALL func%SetScalarFunctionPointer(func=funcPtr)

! Test 1: all time DOFs
BLOCK
  ans = 0.0_DFP
  CALL obj%GetTimeDOFValue( &
    elemsd=shapes, x=x, nsd=3_I4B, times=[1.0_DFP, 3.0_DFP], func=func, &
    ans=ans, tsize=tsize, massMat=massMat, ipiv=ipiv, funcValue=samples, &
    onlyFaceBubble=.FALSE.)
  CALL OK(tsize .EQ. 3_I4B, "tsize = 3")
  CALL OK(ALL(ABS(ans(1:3) - [1.5_DFP, 3.5_DFP, 2.5_DFP]) .LT. tol), &
          "nodal values of t + x")
END BLOCK

! Test 2: only the interior time DOF
BLOCK
  ans = 0.0_DFP
  CALL obj%GetTimeDOFValue( &
    elemsd=shapes, x=x, nsd=3_I4B, times=[1.0_DFP, 3.0_DFP], func=func, &
    ans=ans, tsize=tsize, massMat=massMat, ipiv=ipiv, funcValue=samples, &
    onlyFaceBubble=.TRUE.)
  CALL OK(tsize .EQ. 1_I4B, "bubble tsize = 1")
  CALL OK(ABS(ans(1) - 2.5_DFP) .LT. tol, "bubble value at t = 2")
END BLOCK

CALL func%DEALLOCATE()
CALL obj%DEALLOCATE()

CONTAINS

SUBROUTINE TPlusX(args, nargs, val)
  REAL(DFP), INTENT(IN) :: args(:)
  !! x, y, z, t
  INTEGER(I4B), INTENT(IN) :: nargs
  !! number of arguments
  REAL(DFP), INTENT(INOUT) :: val
  !! function value
  val = args(4) + args(1)
END SUBROUTINE TPlusX

END PROGRAM main
