!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Get the quadrature points on an edge of a quadrangle
!
! Quadrangle_GetFacetQuadraturePoints takes a line rule on [-1, 1]
! (returned in facetQuad) and maps its points to the edge
! localFaceNumber of the quadrangle refelemCoord(1:2, 1:4). Edge k
! joins vertices k and k + 1 (edge 4 joins 4 and 1).
!
! quad%points(1:2, :) holds the mapped points. quad%points(3, :) holds
! the weights of the rule on [-1, 1]; they add up to 2.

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
REAL(DFP) :: xij(2, 4), x0
TYPE(QuadratureOpt_) :: obj

CALL e%SetQuietMode(math%yes)

! biunit square
xij(:, 1) = [-1.0_DFP, -1.0_DFP]
xij(:, 2) = [1.0_DFP, -1.0_DFP]
xij(:, 3) = [1.0_DFP, 1.0_DFP]
xij(:, 4) = [-1.0_DFP, 1.0_DFP]
x0 = 1.0_DFP / SQRT(3.0_DFP)

CALL obj%Initiate(isHomogeneous=math%yes, &
                  quadratureType=[ipopt%GaussLegendre], nips=[2], &
                  topoType=elemopt%quadrangle, nsd=2, xidim=2, &
                  refelemDomain="B", refelemCoord=xij)

! Test 1: edge 2 lies on x = 1, from y = -1 to y = 1
BLOCK
  TYPE(QuadraturePoint_) :: quad, facetQuad
  CALL obj%Quadrangle_GetFacetQuadraturePoints(quad=quad, &
                                               facetQuad=facetQuad, &
                                               localFaceNumber=2)
  CALL OK(SIZE(quad%points, 2) .EQ. 2, "QuadrangleFacet: two points")
  CALL OK(ALL(ABS(quad%points(1, 1:2) - 1.0_DFP) .LT. tol), &
          "QuadrangleFacet: edge 2, x = 1")
  CALL OK(ABS(quad%points(2, 1) + x0) .LT. tol .AND. &
          ABS(quad%points(2, 2) - x0) .LT. tol, &
          "QuadrangleFacet: edge 2, y values")
  CALL OK(ABS(SUM(quad%points(3, 1:2)) - 2.0_DFP) .LT. tol, &
          "QuadrangleFacet: weights of [-1, 1]")
END BLOCK

! Test 2: edge 4 lies on x = -1
BLOCK
  TYPE(QuadraturePoint_) :: quad, facetQuad
  CALL obj%Quadrangle_GetFacetQuadraturePoints(quad=quad, &
                                               facetQuad=facetQuad, &
                                               localFaceNumber=4)
  CALL OK(ALL(ABS(quad%points(1, 1:2) + 1.0_DFP) .LT. tol), &
          "QuadrangleFacet: edge 4, x = -1")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
