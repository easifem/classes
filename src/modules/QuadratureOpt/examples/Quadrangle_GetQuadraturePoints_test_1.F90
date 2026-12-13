!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Get the quadrature points of a quadrangle element
!
! Quadrangle_GetQuadraturePoints fills quad with a tensor-product rule
! on the quadrangle with the vertices refelemCoord(1:2, 1:4). Direction
! 1 uses nips(1) points (or order(1)), direction 2 uses nips(2) points
! (or order(2)).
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
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP) :: xij(2, 4)

CALL e%SetQuietMode(math%yes)

! biunit square
xij(:, 1) = [-1.0_DFP, -1.0_DFP]
xij(:, 2) = [1.0_DFP, -1.0_DFP]
xij(:, 3) = [1.0_DFP, 1.0_DFP]
xij(:, 4) = [-1.0_DFP, 1.0_DFP]

! Test 1: 2 x 2 Gauss-Legendre points
BLOCK
  TYPE(QuadratureOpt_) :: obj
  TYPE(QuadraturePoint_) :: quad
  REAL(DFP) :: integral

  CALL obj%Initiate(isHomogeneous=math%yes, &
                    quadratureType=[ipopt%GaussLegendre], nips=[2], &
                    topoType=elemopt%quadrangle, nsd=2, xidim=2, &
                    refelemDomain="B", refelemCoord=xij)
  CALL obj%Quadrangle_GetQuadraturePoints(quad=quad)

  CALL OK(quad%txi .EQ. 2, "Quadrangle: txi")
  CALL OK(SIZE(quad%points, 2) .EQ. 4, "Quadrangle: 4 points")
  CALL OK(ABS(SUM(quad%points(3, :)) - 4.0_DFP) .LT. tol, &
          "Quadrangle: sum of weights")

  ! integral of x**2 * y**2 on the biunit square is 4/9
  integral = SUM(quad%points(3, :) * quad%points(1, :)**2 &
                 * quad%points(2, :)**2)
  CALL OK(ABS(integral - 4.0_DFP / 9.0_DFP) .LT. tol, &
          "Quadrangle: exact for x**2 * y**2")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 2: 2 x 3 points, one number per direction
BLOCK
  TYPE(QuadratureOpt_) :: obj
  TYPE(QuadraturePoint_) :: quad

  CALL obj%Initiate(isHomogeneous=math%no, &
                    quadratureType=[ipopt%GaussLegendre, &
                                    ipopt%GaussLegendre], &
                    nips=[2, 3], topoType=elemopt%quadrangle, nsd=2, &
                    xidim=2, refelemDomain="B", refelemCoord=xij)
  CALL obj%Quadrangle_GetQuadraturePoints(quad=quad)

  CALL OK(SIZE(quad%points, 2) .EQ. 6, "Quadrangle: 2 x 3 points")
  CALL OK(ABS(SUM(quad%points(3, :)) - 4.0_DFP) .LT. tol, &
          "Quadrangle: 2 x 3 sum of weights")
  CALL obj%DEALLOCATE()
END BLOCK

END PROGRAM main
