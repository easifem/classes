!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: DOF values of the constant function 1
!
! The element is hierarchical of order 2 on the time element [0, 2].
! The constant 1 equals the sum of the two vertex functions. So the
! vertex DOFs are 1 and the bubble DOF is 0.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: ipopt => TypeInterpolationOpt
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: QuadraturePoint_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE OneDimHierarchicalFE_Class, ONLY: OneDimHierarchicalFE_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(OneDimHierarchicalFE_) :: obj
TYPE(QuadraturePoint_) :: quad
TYPE(ElemShapeData_) :: elemsd, geoelemsd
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

! Test 1: all DOFs
BLOCK
  ans = 0.0_DFP
  CALL obj%GetDOFValueFromConstant(elemsd=elemsd, times=times, ans=ans, &
         tsize=tsize, massMat=massMat, ipiv=ipiv, funcValue=funcValue, &
         onlyFaceBubble=.FALSE.)
  CALL OK(tsize .EQ. 3_I4B, "all DOFs: tsize is 3")
  CALL OK(ABS(ans(1) - 1.0_DFP) .LT. tol, "all DOFs: vertex 1 is 1")
  CALL OK(ABS(ans(2) - 1.0_DFP) .LT. tol, "all DOFs: vertex 2 is 1")
  CALL OK(ABS(ans(3)) .LT. tol, "all DOFs: bubble is 0")
END BLOCK

! Test 2: only the bubble DOF
BLOCK
  ans = 1.0_DFP
  CALL obj%GetDOFValueFromConstant(elemsd=elemsd, times=times, ans=ans, &
         tsize=tsize, massMat=massMat, ipiv=ipiv, funcValue=funcValue, &
         onlyFaceBubble=.TRUE.)
  CALL OK(tsize .EQ. 1_I4B, "bubble only: tsize is 1")
  CALL OK(ABS(ans(1)) .LT. tol, "bubble only: bubble is 0")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
