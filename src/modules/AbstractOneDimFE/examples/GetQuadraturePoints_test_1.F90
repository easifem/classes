!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Get the quadrature points of an element

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: ipopt => TypeInterpolationOpt
USE BaseType, ONLY: QuadraturePoint_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE OneDimLagrangeFE_Class, ONLY: OneDimLagrangeFE_
USE QuadraturePoint_Method, ONLY: GetTotalQuadraturePoints
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(OneDimLagrangeFE_) :: obj
TYPE(QuadraturePoint_) :: quad
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(baseContinuity="H1", baseInterpolation="Lagrange", &
                  order=2_I4B, quadratureType=ipopt%GaussLegendre, &
                  quadratureOrder=6_I4B)
CALL obj%GetQuadraturePoints(quad=quad)

! Test 1: number of points
BLOCK
  CALL OK(GetTotalQuadraturePoints(obj=quad) .EQ. 4_I4B, "4 points")
END BLOCK

! Test 2: weights sum to the length of [-1, 1]
BLOCK
  CALL OK(ABS(SUM(quad%points(2, 1:4)) - 2.0_DFP) .LT. tol, &
          "weights sum to 2")
END BLOCK

! Test 3: the rule integrates x**6 exactly
BLOCK
  REAL(DFP) :: val
  val = SUM(quad%points(2, 1:4) * quad%points(1, 1:4)**6)
  CALL OK(ABS(val - 2.0_DFP / 7.0_DFP) .LT. tol, "integral of x**6")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
