!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Get the quadrature points of a line element
!
! Line_GetQuadraturePoints fills quad with the points and weights of
! the rule in direction 1. The segment is refelemCoord(1, 1:2). The
! number of points is nips(1), or the number that integrates a
! polynomial of degree order(1) exactly.
!
! Row 1 of quad%points holds the points; row 2 holds the weights.

PROGRAM main
USE BaseType, ONLY: elemopt => TypeElemNameOpt
USE BaseType, ONLY: ipopt => TypeInterpolationOpt
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: QuadraturePoint_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE LineInterpolationUtility, ONLY: QuadratureNumber_Line
USE QuadratureOpt_Class, ONLY: QuadratureOpt_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP) :: xij(1, 2)

CALL e%SetQuietMode(math%yes)

xij(1, :) = [-1.0_DFP, 1.0_DFP]

! Test 1: two Gauss-Legendre points given by nips
BLOCK
  TYPE(QuadratureOpt_) :: obj
  TYPE(QuadraturePoint_) :: quad
  REAL(DFP) :: x0

  CALL obj%Initiate(isHomogeneous=math%yes, &
                    quadratureType=[ipopt%GaussLegendre], nips=[2], &
                    topoType=elemopt%line, nsd=1, xidim=1, &
                    refelemDomain="B", refelemCoord=xij)
  CALL obj%Line_GetQuadraturePoints(quad=quad)

  x0 = 1.0_DFP / SQRT(3.0_DFP)
  CALL OK(SIZE(quad%points, 2) .EQ. 2, "Line: two points")
  CALL OK(quad%txi .EQ. 1, "Line: txi")
  CALL OK(ABS(quad%points(1, 1) + x0) .LT. tol .AND. &
          ABS(quad%points(1, 2) - x0) .LT. tol, "Line: point values")
  CALL OK(ALL(ABS(quad%points(2, :) - 1.0_DFP) .LT. tol), &
          "Line: weights")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 2: the number of points from the order
BLOCK
  TYPE(QuadratureOpt_) :: obj
  TYPE(QuadraturePoint_) :: quad
  REAL(DFP) :: integral

  CALL obj%Initiate(isHomogeneous=math%yes, &
                    quadratureType=[ipopt%GaussLegendre], order=[5], &
                    topoType=elemopt%line, nsd=1, xidim=1, &
                    refelemDomain="B", refelemCoord=xij)
  CALL obj%Line_GetQuadraturePoints(quad=quad)

  CALL OK(SIZE(quad%points, 2) .EQ. &
          QuadratureNumber_Line(order=5, quadType=ipopt%GaussLegendre), &
          "Line: number of points from order")

  ! integral of x**4 on [-1, 1] is 2/5
  integral = SUM(quad%points(2, :) * quad%points(1, :)**4)
  CALL OK(ABS(integral - 0.4_DFP) .LT. tol, "Line: exact for x**4")
  CALL obj%DEALLOCATE()
END BLOCK

END PROGRAM main
