!> author: Vikas Sharma, Ph. D.
! date: 2026-12-17
! summary: GetGlobalFacetElemShapeData of TriangleH1HierarchicalFE_
!
! A cubic triangle with a reversed facet 1. The hierarchical functions
! already contain the orientation as a sign. The map to the physical
! facet must therefore keep the order of the functions.
! Test 1: the map keeps the local facet functions.
! Test 2: the facet functions are the trace of the cell functions. The
! functions of facet 1 are the cell functions 1, 2, 4 and 5.
! Test 3: cell and facet data give the same points, and the normal of
! facet 1 is (0, -1).

PROGRAM main
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: TypeElemNameOpt
USE BaseType, ONLY: TypeInterpolationOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE TriangleH1HierarchicalFE_Class, ONLY: FE_ => TriangleH1HierarchicalFE_
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
INTEGER(I4B), PARAMETER :: facet = 1_I4B
INTEGER(I4B), PARAMETER :: trace(4) = [1_I4B, 2_I4B, 4_I4B, 5_I4B]

TYPE(FE_) :: obj, geometry
TYPE(ElemShapeData_) :: shapes, geoShapes, facets, geoFacets
TYPE(QuadraturePoint_) :: quad, facetQuad
REAL(DFP) :: xij(2, 3)
REAL(DFP), ALLOCATABLE :: localN(:, :), localdNdXi(:, :, :)
INTEGER(I4B) :: faceOrient(3, 3), nips

CALL e%SetQuietMode(math%yes)

faceOrient = 1_I4B
faceOrient(1, facet) = -1_I4B

CALL obj%Initiate(elemType=TypeElemNameOpt%Triangle, nsd=2_I4B, &
                  baseContinuity="H1", baseInterpolation="Hierarchical", &
                  cellOrder=[3_I4B], tcell=3_I4B, &
                  cellOrient=[1_I4B, 2_I4B, 3_I4B], &
                  faceOrder=RESHAPE([3_I4B], [1, 1]), &
                  faceOrient=faceOrient, tface=3_I4B, &
                  ipType=TypeInterpolationOpt%Equidistance, &
                  quadratureIsHomogeneous=.TRUE., quadratureIsOrder=.TRUE., &
                  quadratureOrder=[6_I4B])

CALL geometry%Initiate(elemType=TypeElemNameOpt%Triangle, nsd=2_I4B, &
                       baseContinuity="H1", &
                       baseInterpolation="Hierarchical", &
                       cellOrder=[1_I4B], tcell=3_I4B, &
                       cellOrient=[1_I4B, 2_I4B, 3_I4B], &
                       faceOrder=RESHAPE([1_I4B], [1, 1]), &
                       faceOrient=RESHAPE([1_I4B], [1, 1]), tface=3_I4B, &
                       ipType=TypeInterpolationOpt%Equidistance, &
                       quadratureIsHomogeneous=.TRUE., &
                       quadratureIsOrder=.TRUE., quadratureOrder=[6_I4B])

xij(:, 1) = [0.0_DFP, 0.0_DFP]
xij(:, 2) = [1.0_DFP, 0.0_DFP]
xij(:, 3) = [0.0_DFP, 1.0_DFP]

CALL obj%GetFacetQuadraturePoints(quad=quad, facetQuad=facetQuad, &
                                  localFaceNumber=facet)
CALL obj%GetLocalFacetElemShapeData( &
  elemsd=shapes, facetElemsd=facets, quad=quad, facetQuad=facetQuad, &
  localFaceNumber=facet)
CALL geometry%GetLocalFacetElemShapeData( &
  elemsd=geoShapes, facetElemsd=geoFacets, quad=quad, &
  facetQuad=facetQuad, localFaceNumber=facet)

nips = facets%nips
localN = facets%N(1:facets%nns, 1:nips)
localdNdXi = facets%dNdXi(1:facets%nns, 1:1, 1:nips)

CALL obj%GetGlobalFacetElemShapeData( &
  elemsd=shapes, facetElemsd=facets, geoElemsd=geoShapes, &
  geoFacetElemsd=geoFacets, xij=xij, localFaceNumber=facet)

! Test 1: the order of the functions does not change
BLOCK
  CALL OK(facets%nns .EQ. 4_I4B, "Cubic facet has four functions")
  CALL OK(ALL(ABS(facets%N(1:4, 1:nips) - localN) .LT. tol), &
          "Facet functions keep their order")
  CALL OK(ALL(ABS(facets%dNdXi(1:4, 1:1, 1:nips) - localdNdXi) .LT. tol), &
          "Facet derivatives keep their order")
END BLOCK

! Test 2: trace of the cell functions on facet 1
BLOCK
  CALL OK(ALL(ABS(shapes%N(trace, 1:nips) - facets%N(1:4, 1:nips)) &
              .LT. tol), "Facet functions match the cell functions")
END BLOCK

! Test 3: geometry of facet 1
BLOCK
  CALL OK(ALL(ABS(shapes%coord(1:2, 1:nips) - facets%coord(1:2, 1:nips)) &
              .LT. tol), "Cell and facet points match")
  CALL OK(ALL(ABS(facets%normal(1, 1:nips)) .LT. tol), "Normal in x")
  CALL OK(ALL(ABS(facets%normal(2, 1:nips) + 1.0_DFP) .LT. tol), &
          "Normal in y")
END BLOCK

CALL obj%DEALLOCATE()
CALL geometry%DEALLOCATE()
IF (ALLOCATED(localN)) DEALLOCATE (localN)
IF (ALLOCATED(localdNdXi)) DEALLOCATE (localdNdXi)
END PROGRAM main
