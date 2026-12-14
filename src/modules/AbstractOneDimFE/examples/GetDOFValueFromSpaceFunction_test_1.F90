!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: DOF values of f(x) = x**2 on the line element [1, 3]
!
! The element is hierarchical of order 2. It has two vertex DOFs and
! one bubble DOF. The quadratic f lies in the space of the element, so
! the DOF values reproduce f exactly:
!
! - the vertex DOFs are f(1) = 1 and f(3) = 9,
! - the bubble DOF times the bubble function is f - (linear part),
!   that is, x**2 - 4 x + 3.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: ipopt => TypeInterpolationOpt
USE BaseType, ONLY: varopt => TypeFEVariableOpt
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: InterfaceScalarSubroutine
USE BaseType, ONLY: QuadraturePoint_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE OneDimHierarchicalFE_Class, ONLY: OneDimHierarchicalFE_
USE Test_Method, ONLY: OK
USE UserFunction_Class, ONLY: UserFunction_
IMPLICIT NONE

TYPE(OneDimHierarchicalFE_) :: obj
TYPE(QuadraturePoint_) :: quad
TYPE(ElemShapeData_) :: elemsd, geoelemsd
TYPE(UserFunction_) :: func
PROCEDURE(InterfaceScalarSubroutine), POINTER :: fptr
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP) :: xij(1, 2), ans(10), massMat(10, 10), funcValue(10)
INTEGER(I4B) :: ipiv(10), tsize

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(baseContinuity="H1", baseInterpolation="Hierarchy", &
                  order=2_I4B, quadratureType=ipopt%GaussLegendre, &
                  quadratureOrder=4_I4B)
xij(1, :) = [1.0_DFP, 3.0_DFP]
CALL obj%GetGlobalElemShapeData2(elemsd=elemsd, xij=xij, &
                                 geoelemsd=geoelemsd, quad=quad)

CALL func%Initiate(name="f", returnType=varopt%scalar, &
                   argType=varopt%space, numArgs=1_I4B, numReturns=1_I4B)
fptr => xsquare
CALL func%SetScalarFunctionPointer(func=fptr)

! Test 1: all DOFs
BLOCK
  ans = 0.0_DFP
  CALL obj%GetDOFValueFromSpaceFunction(elemsd=elemsd, x=xij(1, :), &
         func=func, ans=ans, tsize=tsize, massMat=massMat, ipiv=ipiv, &
         funcValue=funcValue, onlyFaceBubble=.FALSE.)
  CALL OK(tsize .EQ. 3_I4B, "all DOFs: tsize is 3")
  CALL OK(ABS(ans(1) - 1.0_DFP) .LT. tol, "all DOFs: vertex 1 is 1")
  CALL OK(ABS(ans(2) - 9.0_DFP) .LT. tol, "all DOFs: vertex 2 is 9")
  CALL OK(BubbleIsExact(ans(3)), "all DOFs: bubble reproduces f")
END BLOCK

! Test 2: only the bubble DOF
BLOCK
  ans = 0.0_DFP
  CALL obj%GetDOFValueFromSpaceFunction(elemsd=elemsd, x=xij(1, :), &
         func=func, ans=ans, tsize=tsize, massMat=massMat, ipiv=ipiv, &
         funcValue=funcValue, onlyFaceBubble=.TRUE.)
  CALL OK(tsize .EQ. 1_I4B, "bubble only: tsize is 1")
  CALL OK(BubbleIsExact(ans(1)), "bubble only: bubble reproduces f")
END BLOCK

! Test 3: order 1 returns the vertex values
BLOCK
  TYPE(ElemShapeData_) :: elemsd1, geoelemsd1
  TYPE(QuadraturePoint_) :: quad1
  CALL obj%SetOrder(order=1_I4B)
  CALL obj%GetGlobalElemShapeData2(elemsd=elemsd1, xij=xij, &
                                   geoelemsd=geoelemsd1, quad=quad1)
  ans = 0.0_DFP
  CALL obj%GetDOFValueFromSpaceFunction(elemsd=elemsd1, x=xij(1, :), &
         func=func, ans=ans, tsize=tsize, massMat=massMat, ipiv=ipiv, &
         funcValue=funcValue, onlyFaceBubble=.FALSE.)
  CALL OK(tsize .EQ. 2_I4B, "order 1: tsize is 2")
  CALL OK(ABS(ans(1) - 1.0_DFP) .LT. tol .AND. &
          ABS(ans(2) - 9.0_DFP) .LT. tol, "order 1: vertex values")
END BLOCK

CALL obj%DEALLOCATE()

CONTAINS

SUBROUTINE xsquare(args, nargs, val)
  REAL(DFP), INTENT(IN) :: args(:)
  INTEGER(I4B), INTENT(IN) :: nargs
  REAL(DFP), INTENT(INOUT) :: val
  val = args(1)**2
END SUBROUTINE xsquare

! The bubble DOF b is right if b * N3 = x**2 - 4 x + 3 at every point.
FUNCTION BubbleIsExact(b) RESULT(isok)
  REAL(DFP), INTENT(IN) :: b
  LOGICAL :: isok
  REAL(DFP) :: x
  INTEGER(I4B) :: ipt
  isok = .TRUE.
  DO ipt = 1, elemsd%nips
    x = elemsd%coord(1, ipt)
    isok = isok .AND. ABS(b * elemsd%N(3, ipt) &
                          - (x**2 - 4.0_DFP * x + 3.0_DFP)) .LT. tol
  END DO
END FUNCTION BubbleIsExact

END PROGRAM main
