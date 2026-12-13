!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Get the quadrature points of a triangle element
!
! Triangle_GetQuadraturePoints fills quad with the points and weights
! of a triangle rule. The triangle has the vertices
! refelemCoord(1:2, 1:3). The weights add up to its area. The number
! of points comes from order(1), or is nips(1).
!
! Rows 1:2 of quad%points hold the points; row 3 holds the weights.

PROGRAM main
USE BaseType, ONLY: elemopt => TypeElemNameOpt
USE BaseType, ONLY: ipopt => TypeInterpolationOpt
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: QuadraturePoint_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE QuadratureOpt_Class, ONLY: QuadratureOpt_
USE Test_Method, ONLY: OK
USE TriangleInterpolationUtility, ONLY: QuadratureNumber_Triangle
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP) :: xij(2, 3)
TYPE(QuadratureOpt_) :: obj
TYPE(QuadraturePoint_) :: quad

CALL e%SetQuietMode(math%yes)

! unit triangle (0,0), (1,0), (0,1)
xij(:, 1) = [0.0_DFP, 0.0_DFP]
xij(:, 2) = [1.0_DFP, 0.0_DFP]
xij(:, 3) = [0.0_DFP, 1.0_DFP]

CALL obj%Initiate(isHomogeneous=math%yes, &
                  quadratureType=[ipopt%GaussLegendre], order=[2], &
                  topoType=elemopt%triangle, nsd=2, xidim=2, &
                  refelemDomain="U", refelemCoord=xij)
CALL obj%Triangle_GetQuadraturePoints(quad=quad)

! Test 1: the size of quad
BLOCK
  CALL OK(quad%txi .EQ. 2, "Triangle: txi")
  CALL OK(SIZE(quad%points, 2) .EQ. &
          QuadratureNumber_Triangle(order=2, &
                                    quadType=ipopt%GaussLegendre), &
          "Triangle: number of points")
END BLOCK

! Test 2: the weights add up to the area 1/2
BLOCK
  CALL OK(ABS(SUM(quad%points(3, :)) - 0.5_DFP) .LT. tol, &
          "Triangle: sum of weights")
END BLOCK

! Test 3: the rule integrates x*y exactly (1/24)
BLOCK
  REAL(DFP) :: integral
  integral = SUM(quad%points(3, :) * quad%points(1, :) * quad%points(2, :))
  CALL OK(ABS(integral - 1.0_DFP / 24.0_DFP) .LT. tol, &
          "Triangle: exact for x*y")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
