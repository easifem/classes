!> author: Vikas Sharma, Ph. D.
! date: 2026-12-22
! summary: Hierarchical shape data on a triangle with a Lagrange geometry
!
! The solution space is hierarchical of order 3. The geometry is linear
! Lagrange, as in a mesh. The cell has the vertices (0,0), (2,0) and (0,3).
!
! The vertex functions are the barycentric coordinates. So the function of
! vertex 2 is x / 2 and the function of vertex 3 is y / 3.
!
! - The weights times the Jacobian add up to the area 3.
! - The quadrature points have the centroid (2/3, 1).
! - At each quadrature point, the vertex functions match the physical
!   coordinates of the point.
! - The physical gradients of the vertex functions 2 and 3 are (1/2, 0)
!   and (0, 1/3).
! - Each edge has its exact length and its unit outward normal. The edge
!   points are the cell points, and the vertex functions match their
!   coordinates.

PROGRAM main
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: TypeElemNameOpt
USE BaseType, ONLY: TypeInterpolationOpt
USE Display_Method, ONLY: ToString
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE TriangleH1HierarchicalFE_Class, ONLY: FE_ => TriangleH1HierarchicalFE_
USE TriangleH1LagrangeFE_Class, ONLY: GeoFE_ => TriangleH1LagrangeFE_
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
! Length and outward normal of each edge
REAL(DFP), PARAMETER :: lengths(3) = [2.0_DFP, SQRT(13.0_DFP), 3.0_DFP]
REAL(DFP), PARAMETER :: normals(2, 3) = RESHAPE([ &
                        0.0_DFP, -1.0_DFP, &
                        3.0_DFP / SQRT(13.0_DFP), &
                        2.0_DFP / SQRT(13.0_DFP), &
                        -1.0_DFP, 0.0_DFP], [2, 3])
TYPE(FE_) :: obj
TYPE(GeoFE_) :: geo
TYPE(ElemShapeData_) :: shapes, geoShapes, facets, geoFacets
TYPE(QuadraturePoint_) :: quad, facetQuad
REAL(DFP) :: xij(2, 3), wj(100)
INTEGER(I4B) :: n, iface, q
LOGICAL :: isok

CALL obj%Initiate(elemType=TypeElemNameOpt%Triangle, nsd=2_I4B, &
                  baseContinuity="H1", baseInterpolation="Hierarchy", &
                  cellOrder=[3_I4B], tcell=2_I4B, &
                  cellOrient=[1_I4B, 2_I4B, 3_I4B], &
                  faceOrder=RESHAPE([3_I4B, 3_I4B, 3_I4B], [1, 3]), &
                  faceOrient=RESHAPE([1_I4B, 1_I4B, 1_I4B], [1, 3]), &
                  tface=3_I4B, ipType=TypeInterpolationOpt%Equidistance, &
                  quadratureIsHomogeneous=.TRUE., &
                  quadratureIsOrder=.TRUE., quadratureOrder=[6_I4B])

CALL geo%Initiate(elemType=TypeElemNameOpt%Triangle, nsd=2_I4B, &
                  baseContinuity="H1", baseInterpolation="Lagrange", &
                  order=1_I4B, ipType=TypeInterpolationOpt%Equidistance, &
                  quadratureIsHomogeneous=.TRUE., &
                  quadratureIsOrder=.TRUE., quadratureOrder=[6_I4B])

xij(:, 1) = [0.0_DFP, 0.0_DFP]
xij(:, 2) = [2.0_DFP, 0.0_DFP]
xij(:, 3) = [0.0_DFP, 3.0_DFP]

CALL obj%GetQuadraturePoints(quad)
CALL obj%GetLocalElemShapeData(elemsd=shapes, quad=quad)
CALL geo%GetLocalElemShapeData(elemsd=geoShapes, quad=quad)
CALL obj%GetGlobalElemShapeData(elemsd=shapes, xij=xij, &
                                geoelemsd=geoShapes)
n = shapes%nips
wj(1:n) = shapes%ws(1:n) * shapes%js(1:n)

CALL OK(ABS(SUM(wj(1:n)) - 3.0_DFP) < tol, "area 3")
CALL OK(ABS(SUM(wj(1:n) * shapes%coord(1, 1:n)) / 3.0_DFP &
            - 2.0_DFP / 3.0_DFP) < tol .AND. &
        ABS(SUM(wj(1:n) * shapes%coord(2, 1:n)) / 3.0_DFP - 1.0_DFP) &
        < tol, "centroid (2/3, 1)")
CALL OK(MAXVAL(ABS(shapes%N(2, 1:n) - shapes%coord(1, 1:n) / 2.0_DFP)) &
        < tol .AND. &
        MAXVAL(ABS(shapes%N(3, 1:n) - shapes%coord(2, 1:n) / 3.0_DFP)) &
        < tol, "vertex functions match the point coordinates")
CALL OK(MAXVAL(ABS(shapes%dNdXt(2, 1, 1:n) - 0.5_DFP)) < tol .AND. &
        MAXVAL(ABS(shapes%dNdXt(2, 2, 1:n))) < tol .AND. &
        MAXVAL(ABS(shapes%dNdXt(3, 1, 1:n))) < tol .AND. &
        MAXVAL(ABS(shapes%dNdXt(3, 2, 1:n) - 1.0_DFP / 3.0_DFP)) < tol, &
        "physical gradients of the vertex functions")

! Edges
DO iface = 1, 3
  CALL obj%GetFacetQuadraturePoints(quad=quad, facetQuad=facetQuad, &
                                    localFaceNumber=iface)
  CALL obj%GetLocalFacetElemShapeData( &
    elemsd=shapes, facetElemsd=facets, quad=quad, facetQuad=facetQuad, &
    localFaceNumber=iface)
  CALL geo%GetLocalFacetElemShapeData( &
    elemsd=geoShapes, facetElemsd=geoFacets, quad=quad, &
    facetQuad=facetQuad, localFaceNumber=iface)
  CALL obj%GetGlobalFacetElemShapeData( &
    elemsd=shapes, facetElemsd=facets, localFaceNumber=iface, &
    geoElemsd=geoShapes, geoFacetElemsd=geoFacets, xij=xij)
  n = facets%nips

  CALL OK(ABS(SUM(facets%ws(1:n) * facets%js(1:n)) - lengths(iface)) &
          < tol, "edge "//ToString(iface)//": length")
  isok = .TRUE.
  DO q = 1, n
    isok = isok .AND. ALL(ABS(facets%normal(1:2, q) - normals(:, iface)) &
                          < tol)
  END DO
  CALL OK(isok, "edge "//ToString(iface)//": unit outward normal")
  CALL OK(ALL(ABS(facets%coord(1:2, 1:n) - shapes%coord(1:2, 1:n)) &
              < tol), "edge "//ToString(iface)//": same points as cell")
  CALL OK(MAXVAL(ABS(shapes%N(2, 1:n) - shapes%coord(1, 1:n) / 2.0_DFP)) &
          < tol .AND. &
          MAXVAL(ABS(shapes%N(3, 1:n) - shapes%coord(2, 1:n) / 3.0_DFP)) &
          < tol, "edge "//ToString(iface)//": vertex functions")
END DO

CALL obj%DEALLOCATE()
CALL geo%DEALLOCATE()
END PROGRAM main
