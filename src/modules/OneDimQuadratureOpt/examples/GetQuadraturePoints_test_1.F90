!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: GetQuadraturePoints on the biunit and on the unit line

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: qpopt => TypeQuadratureOpt
USE BaseType, ONLY: QuadraturePoint_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE OneDimQuadratureOpt_Class, ONLY: OneDimQuadratureOpt_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

CALL e%SetQuietMode(math%yes)

! Test 1: two Gauss-Legendre points on [-1, 1]
BLOCK
  TYPE(OneDimQuadratureOpt_) :: obj
  TYPE(QuadraturePoint_) :: quad
  REAL(DFP) :: x
  CALL obj%Initiate(quadratureType=qpopt%GaussLegendre, order=3_I4B)
  CALL obj%GetQuadraturePoints(quad=quad)
  x = 1.0_DFP / SQRT(3.0_DFP)
  CALL OK(quad%txi .EQ. 1_I4B, "txi is 1")
  CALL OK(SIZE(quad%points, 1) .EQ. 2_I4B, "2 rows: point and weight")
  CALL OK(SIZE(quad%points, 2) .EQ. 2_I4B, "2 points")
  CALL OK(ABS(quad%points(1, 1) + x) .LT. tol .AND. &
          ABS(quad%points(1, 2) - x) .LT. tol, "points are -+1/sqrt(3)")
  CALL OK(ALL(ABS(quad%points(2, :) - 1.0_DFP) .LT. tol), "weights 1")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 2: the same rule mapped to [0, 1]
BLOCK
  TYPE(OneDimQuadratureOpt_) :: obj
  TYPE(QuadraturePoint_) :: quad
  REAL(DFP) :: x
  CALL obj%Initiate(quadratureType=qpopt%GaussLegendre, order=3_I4B, &
                    refelemCoord=RESHAPE([0.0_DFP, 1.0_DFP], [1, 2]))
  CALL obj%GetQuadraturePoints(quad=quad)
  x = 0.5_DFP / SQRT(3.0_DFP)
  CALL OK(ABS(quad%points(1, 1) - (0.5_DFP - x)) .LT. tol .AND. &
          ABS(quad%points(1, 2) - (0.5_DFP + x)) .LT. tol, &
          "points are 1/2 -+ 1/(2 sqrt(3))")
  CALL OK(ALL(ABS(quad%points(2, :) - 0.5_DFP) .LT. tol), "weights 1/2")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 3: Gauss-Legendre-Lobatto with 3 points includes the end points
BLOCK
  TYPE(OneDimQuadratureOpt_) :: obj
  TYPE(QuadraturePoint_) :: quad
  CALL obj%Initiate(quadratureType=qpopt%GaussLegendreLobatto, &
                    nips=3_I4B)
  CALL obj%GetQuadraturePoints(quad=quad)
  CALL OK(ABS(quad%points(1, 1) + 1.0_DFP) .LT. tol, "first is -1")
  CALL OK(ABS(quad%points(1, 2)) .LT. tol, "middle is 0")
  CALL OK(ABS(quad%points(1, 3) - 1.0_DFP) .LT. tol, "last is 1")
  CALL OK(ABS(quad%points(2, 2) - 4.0_DFP / 3.0_DFP) .LT. tol, &
          "middle weight is 4/3")
  CALL obj%DEALLOCATE()
END BLOCK

END PROGRAM main
