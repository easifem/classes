!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Build the quadrature points on one facet of a triangle
!
! GetFacetQuadraturePoints is implemented by the child class. facetQuad
! holds the points in the reference coordinate of the edge. quad holds
! the same points in the reference coordinates of the cell. Both have
! one column per point. The test checks every edge of the triangle.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: TypeElemNameOpt
USE BaseType, ONLY: TypeInterpolationOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE TriangleH1LagrangeFE_Class, ONLY: TriangleH1LagrangeFE_
IMPLICIT NONE
TYPE(TriangleH1LagrangeFE_) :: obj
TYPE(QuadraturePoint_) :: quad, facetQuad
INTEGER(I4B) :: iface, nips1

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(elemType=TypeElemNameOpt%Triangle, nsd=2_I4B, &
                  baseContinuity="H1", baseInterpolation="Lagrange", &
                  order=1_I4B, ipType=TypeInterpolationOpt%Equidistance, &
                  quadratureIsHomogeneous=.TRUE., &
                  quadratureIsOrder=.TRUE., quadratureOrder=[4_I4B])

! Test 1: first edge
BLOCK
  CALL obj%GetFacetQuadraturePoints(quad=quad, facetQuad=facetQuad, &
                                    localFaceNumber=1_I4B)
  nips1 = SIZE(facetQuad%points, 2)
  CALL OK(nips1 .GT. 0_I4B, "edge 1: points exist")
  CALL OK(facetQuad%txi .EQ. 1_I4B, "edge 1: one edge coordinate")
  CALL OK(quad%txi .EQ. 2_I4B, "edge 1: two cell coordinates")
  CALL OK(SIZE(quad%points, 2) .EQ. nips1, "edge 1: same count")
  CALL OK(ALL(facetQuad%points(2, 1:nips1) .GT. 0.0_DFP), &
          "edge 1: positive weights")
END BLOCK

! Test 2: every edge has the same number of points
BLOCK
  LOGICAL :: isok
  isok = .TRUE.
  DO iface = 2, 3
    CALL obj%GetFacetQuadraturePoints(quad=quad, facetQuad=facetQuad, &
                                      localFaceNumber=iface)
    isok = isok .AND. (SIZE(facetQuad%points, 2) .EQ. nips1) &
           .AND. (SIZE(quad%points, 2) .EQ. nips1)
  END DO
  CALL OK(isok, "edges 2 and 3: same count as edge 1")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
