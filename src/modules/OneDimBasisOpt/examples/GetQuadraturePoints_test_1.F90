!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: GetQuadraturePoints returns the Gauss-Legendre points

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: ipopt => TypeInterpolationOpt
USE BaseType, ONLY: QuadraturePoint_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE OneDimBasisOpt_Class, ONLY: OneDimBasisOpt_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(OneDimBasisOpt_) :: obj
TYPE(QuadraturePoint_) :: quad
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(baseContinuity="H1", baseInterpolation="Lagrange", &
                  order=1_I4B, quadratureType=ipopt%GaussLegendre, &
                  quadratureOrder=3_I4B)

CALL obj%GetQuadraturePoints(quad=quad)

! Test 1: two points on the biunit line, one coordinate each
BLOCK
  CALL OK(quad%txi .EQ. 1_I4B, "txi is 1")
  CALL OK(SIZE(quad%points, 2) .EQ. 2_I4B, "2 points")
END BLOCK

! Test 2: points are -1/sqrt(3) and 1/sqrt(3), in increasing order
BLOCK
  REAL(DFP) :: x
  x = 1.0_DFP / SQRT(3.0_DFP)
  CALL OK(ABS(quad%points(1, 1) + x) .LT. tol, "first point")
  CALL OK(ABS(quad%points(1, 2) - x) .LT. tol, "second point")
END BLOCK

! Test 3: weights are 1 and sum to the length 2
BLOCK
  CALL OK(ALL(ABS(quad%points(2, 1:2) - 1.0_DFP) .LT. tol), &
          "weights are 1")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
