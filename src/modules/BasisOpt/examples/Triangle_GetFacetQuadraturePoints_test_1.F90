!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Triangle_GetFacetQuadraturePoints puts points on one edge

PROGRAM main
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: TypeElemNameOpt
USE BaseType, ONLY: math => TypeMathOpt
USE BasisOpt_Class, ONLY: BasisOpt_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE QuadraturePoint_Method, ONLY: GetTotalQuadraturePoints
USE Test_Method, ONLY: OK
IMPLICIT NONE
TYPE(BasisOpt_) :: obj
TYPE(QuadraturePoint_) :: quad, facetQuad
INTEGER(I4B) :: nrow, ncol, n, nf
REAL(DFP) :: coord(3, 8)
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(elemType=TypeElemNameOpt%Triangle, nsd=2_I4B, &
                  baseContinuity="H1", baseInterpolation="Lagrange", &
                  order=2_I4B, quadratureIsHomogeneous=math%yes, &
                  quadratureIsOrder=math%yes, quadratureOrder=[4_I4B])
CALL obj%GetRefElemCoord(ans=coord, nrow=nrow, ncol=ncol)

! Edge 1 joins vertex 1 and vertex 2; both have the same y.
CALL obj%Triangle_GetFacetQuadraturePoints( &
  quad=quad, facetQuad=facetQuad, localFaceNumber=1_I4B)
n = GetTotalQuadraturePoints(quad)
nf = GetTotalQuadraturePoints(facetQuad)

! Test 1: cell and facet rules have the same number of points
BLOCK
  CALL OK(n .GT. 0_I4B, "nonempty rule")
  CALL OK(n .EQ. nf, "same count in cell and facet rules")
END BLOCK

! Test 2: the cell points lie on edge 1
BLOCK
  CALL OK(ALL(ABS(quad%points(2, 1:n) - coord(2, 1)) .LT. tol), &
          "y equals the y of edge 1")
  CALL OK(ALL(quad%points(1, 1:n) .GE. coord(1, 1) - tol .AND. &
              quad%points(1, 1:n) .LE. coord(1, 2) + tol), &
          "x between the edge end points")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
