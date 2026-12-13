!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: DOF values of f(t) = t**2 on the time element [0, 2]
!
! The element is hierarchical of order 2. It has two vertex DOFs and
! one bubble DOF. The quadratic f lies in the space of the element, so
! the DOF values reproduce f exactly:
!
! - the vertex DOFs are f(0) = 0 and f(2) = 4,
! - the bubble DOF times the bubble function is f - (linear part).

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
REAL(DFP), PARAMETER :: times(2) = [0.0_DFP, 2.0_DFP]
REAL(DFP) :: ans(10), massMat(10, 10), funcValue(10)
INTEGER(I4B) :: ipiv(10), tsize

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(baseContinuity="H1", baseInterpolation="Hierarchy", &
                  order=2_I4B, quadratureType=ipopt%GaussLegendre, &
                  quadratureOrder=4_I4B)
CALL obj%GetGlobalTimeElemShapeData(elemsd=elemsd, times=times, &
                                    geoelemsd=geoelemsd, quad=quad)

CALL func%Initiate(name="f", returnType=varopt%scalar, &
                   argType=varopt%time, numArgs=1_I4B, numReturns=1_I4B)
fptr => tsquare
CALL func%SetScalarFunctionPointer(func=fptr)

! Test 1: all DOFs
BLOCK
  ans = 0.0_DFP
  CALL obj%GetDOFValueFromTimeFunction(elemsd=elemsd, times=times, &
         func=func, ans=ans, tsize=tsize, massMat=massMat, ipiv=ipiv, &
         funcValue=funcValue, onlyFaceBubble=.FALSE.)
  CALL OK(tsize .EQ. 3_I4B, "all DOFs: tsize is 3")
  CALL OK(ABS(ans(1)) .LT. tol, "all DOFs: vertex 1 is f(0) = 0")
  CALL OK(ABS(ans(2) - 4.0_DFP) .LT. tol, "all DOFs: vertex 2 is 4")
  CALL OK(BubbleIsExact(ans(3)), "all DOFs: bubble reproduces f")
END BLOCK

! Test 2: only the bubble DOF
BLOCK
  ans = 0.0_DFP
  CALL obj%GetDOFValueFromTimeFunction(elemsd=elemsd, times=times, &
         func=func, ans=ans, tsize=tsize, massMat=massMat, ipiv=ipiv, &
         funcValue=funcValue, onlyFaceBubble=.TRUE.)
  CALL OK(tsize .EQ. 1_I4B, "bubble only: tsize is 1")
  CALL OK(BubbleIsExact(ans(1)), "bubble only: bubble reproduces f")
END BLOCK

CALL obj%DEALLOCATE()

CONTAINS

SUBROUTINE tsquare(args, nargs, val)
  REAL(DFP), INTENT(IN) :: args(:)
  INTEGER(I4B), INTENT(IN) :: nargs
  REAL(DFP), INTENT(INOUT) :: val
  val = args(1)**2
END SUBROUTINE tsquare

! The bubble DOF b is right if b * N3 = t**2 - 2 t at every point.
FUNCTION BubbleIsExact(b) RESULT(isok)
  REAL(DFP), INTENT(IN) :: b
  LOGICAL :: isok
  REAL(DFP) :: t
  INTEGER(I4B) :: ipt
  isok = .TRUE.
  DO ipt = 1, elemsd%nips
    t = elemsd%coord(1, ipt)
    isok = isok .AND. &
           ABS(b * elemsd%N(3, ipt) - (t**2 - 2.0_DFP * t)) .LT. tol
  END DO
END FUNCTION BubbleIsExact

END PROGRAM main
