!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Get the quadrature points on an edge of a triangle
!
! Triangle_GetFacetQuadraturePoints takes a line rule on [-1, 1]
! (returned in facetQuad) and maps its points to the edge
! localFaceNumber of the triangle refelemCoord(1:2, 1:3). Edge 1 joins
! vertices 1 and 2, edge 2 joins 2 and 3, edge 3 joins 3 and 1.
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
REAL(DFP) :: xij(2, 3), x0
TYPE(QuadratureOpt_) :: obj

CALL e%SetQuietMode(math%yes)

! unit triangle (0,0), (1,0), (0,1)
xij(:, 1) = [0.0_DFP, 0.0_DFP]
xij(:, 2) = [1.0_DFP, 0.0_DFP]
xij(:, 3) = [0.0_DFP, 1.0_DFP]
x0 = 1.0_DFP / SQRT(3.0_DFP)

CALL obj%Initiate(isHomogeneous=math%yes, &
                  quadratureType=[ipopt%GaussLegendre], nips=[2], &
                  topoType=elemopt%triangle, nsd=2, xidim=2, &
                  refelemDomain="U", refelemCoord=xij)

! Test 1: edge 1 lies on y = 0
BLOCK
  TYPE(QuadraturePoint_) :: quad, facetQuad
  CALL obj%Triangle_GetFacetQuadraturePoints(quad=quad, &
                                             facetQuad=facetQuad, &
                                             localFaceNumber=1)
  CALL OK(SIZE(quad%points, 2) .EQ. 2, "TriangleFacet: two points")
  CALL OK(quad%txi .EQ. 2 .AND. facetQuad%txi .EQ. 1, &
          "TriangleFacet: txi")
  CALL OK(ALL(ABS(quad%points(2, 1:2)) .LT. tol), &
          "TriangleFacet: edge 1, y = 0")
  CALL OK(ABS(quad%points(1, 1) - 0.5_DFP * (1.0_DFP - x0)) .LT. tol, &
          "TriangleFacet: edge 1, first x")
  CALL OK(ABS(facetQuad%points(1, 2) - x0) .LT. tol, &
          "TriangleFacet: facet point on [-1, 1]")
  CALL OK(ABS(SUM(quad%points(3, 1:2)) - 2.0_DFP) .LT. tol, &
          "TriangleFacet: weights of [-1, 1]")
END BLOCK

! Test 2: edge 2 lies on x + y = 1
BLOCK
  TYPE(QuadraturePoint_) :: quad, facetQuad
  CALL obj%Triangle_GetFacetQuadraturePoints(quad=quad, &
                                             facetQuad=facetQuad, &
                                             localFaceNumber=2)
  CALL OK(ALL(ABS(quad%points(1, 1:2) + quad%points(2, 1:2) &
                  - 1.0_DFP) .LT. tol), "TriangleFacet: edge 2")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
