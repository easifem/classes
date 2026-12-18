!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: GetDOFValueFromSpaceFunction of OneDimLagrangeFE_
!
! A quadratic Lagrange element on the interval x = [2, 4] samples
! u(x) = x * x at its nodes. The nodes are the two end points, then the
! mid point. So the DOFs are [4, 16, 9]. With onlyFaceBubble true only
! the mid point value 9 is returned.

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

CALL func%Initiate(NAME="square", returnType=TypeFEVariableOpt%scalar, &
                   argType=TypeFEVariableOpt%space, numArgs=1_I4B, &
                   numReturns=1_I4B)
funcPtr => Square
CALL func%SetScalarFunctionPointer(func=funcPtr)

! Test 1: all nodal values
BLOCK
  ans = 0.0_DFP
  CALL obj%GetDOFValueFromSpaceFunction( &
    elemsd=shapes, x=[2.0_DFP, 4.0_DFP], func=func, ans=ans, tsize=tsize, &
    massMat=massMat, ipiv=ipiv, funcValue=samples, onlyFaceBubble=.FALSE.)
  CALL OK(tsize .EQ. 3_I4B, "tsize = 3")
  CALL OK(ALL(ABS(ans(1:3) - [4.0_DFP, 16.0_DFP, 9.0_DFP]) .LT. tol), &
          "nodal values of x*x on [2, 4]")
END BLOCK

! Test 2: only the interior value
BLOCK
  ans = 0.0_DFP
  CALL obj%GetDOFValueFromSpaceFunction( &
    elemsd=shapes, x=[2.0_DFP, 4.0_DFP], func=func, ans=ans, tsize=tsize, &
    massMat=massMat, ipiv=ipiv, funcValue=samples, onlyFaceBubble=.TRUE.)
  CALL OK(tsize .EQ. 1_I4B, "bubble tsize = 1")
  CALL OK(ABS(ans(1) - 9.0_DFP) .LT. tol, "bubble value at x = 3")
END BLOCK

CALL func%DEALLOCATE()
CALL obj%DEALLOCATE()

CONTAINS

SUBROUTINE Square(args, nargs, val)
  REAL(DFP), INTENT(IN) :: args(:)
  !! x
  INTEGER(I4B), INTENT(IN) :: nargs
  !! number of arguments
  REAL(DFP), INTENT(INOUT) :: val
  !! function value
  val = args(1) * args(1)
END SUBROUTINE Square

END PROGRAM main
