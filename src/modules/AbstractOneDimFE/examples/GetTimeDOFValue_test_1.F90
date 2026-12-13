!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Time DOF values of a space-time function at one space point
!
! The function is f(x, y, z, t) = x + t**2. The test fixes the space
! point x = 0.5 and works on the time element [0, 2]. The element is
! hierarchical of order 2, so f(0.5, t) lies in its space and the DOF
! values reproduce it exactly:
!
! - the vertex DOFs are f(0.5, 0) = 0.5 and f(0.5, 2) = 4.5,
! - the bubble DOF times the bubble function is t**2 - 2 t.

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
                   argType=varopt%spacetime, numArgs=4_I4B, &
                   numReturns=1_I4B)
fptr => stfunc
CALL func%SetScalarFunctionPointer(func=fptr)

! Test 1: all DOFs
BLOCK
  ans = 0.0_DFP
  CALL obj%GetTimeDOFValue(elemsd=elemsd, x=[0.5_DFP], nsd=1_I4B, &
         times=times, func=func, ans=ans, tsize=tsize, massMat=massMat, &
         ipiv=ipiv, funcValue=funcValue, onlyFaceBubble=.FALSE.)
  CALL OK(tsize .EQ. 3_I4B, "all DOFs: tsize is 3")
  CALL OK(ABS(ans(1) - 0.5_DFP) .LT. tol, "all DOFs: vertex 1 is 0.5")
  CALL OK(ABS(ans(2) - 4.5_DFP) .LT. tol, "all DOFs: vertex 2 is 4.5")
  CALL OK(BubbleIsExact(ans(3)), "all DOFs: bubble reproduces f")
END BLOCK

! Test 2: only the bubble DOF
BLOCK
  ans = 0.0_DFP
  CALL obj%GetTimeDOFValue(elemsd=elemsd, x=[0.5_DFP], nsd=1_I4B, &
         times=times, func=func, ans=ans, tsize=tsize, massMat=massMat, &
         ipiv=ipiv, funcValue=funcValue, onlyFaceBubble=.TRUE.)
  CALL OK(tsize .EQ. 1_I4B, "bubble only: tsize is 1")
  CALL OK(BubbleIsExact(ans(1)), "bubble only: bubble reproduces f")
END BLOCK

CALL obj%DEALLOCATE()

CONTAINS

! args = [x, y, z, t]
SUBROUTINE stfunc(args, nargs, val)
  REAL(DFP), INTENT(IN) :: args(:)
  INTEGER(I4B), INTENT(IN) :: nargs
  REAL(DFP), INTENT(INOUT) :: val
  val = args(1) + args(4)**2
END SUBROUTINE stfunc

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
