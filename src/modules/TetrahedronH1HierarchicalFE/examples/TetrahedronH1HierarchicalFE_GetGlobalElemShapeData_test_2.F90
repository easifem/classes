!> author: Vikas Sharma, Ph. D.
! date: 2026-12-22
! summary: Hierarchical shape data on a tetrahedron with a Lagrange
!   geometry
!
! The solution space is hierarchical of order 3. The geometry is linear
! Lagrange, as in a mesh. The cell has the vertices (0,0,0), (2,0,0),
! (0,1,0) and (0,0,3).
!
! The vertex functions are the barycentric coordinates. So the functions
! of the vertices 2, 3 and 4 are x / 2, y and z / 3.
!
! - The weights times the Jacobian add up to the volume 1.
! - The quadrature points have the centroid (1/2, 1/4, 3/4).
! - At each quadrature point, the vertex functions match the physical
!   coordinates of the point.
! - The physical gradients of the vertex functions 2, 3 and 4 are
!   (1/2, 0, 0), (0, 1, 0) and (0, 0, 1/3).
! - Each face has its exact area and its unit outward normal. The face
!   points are the cell points, and the vertex functions match their
!   coordinates.

PROGRAM main
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: TypeInterpolationOpt
USE Display_Method, ONLY: ToString
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE TetrahedronH1HierarchicalFE_Class, ONLY: &
  FE_ => TetrahedronH1HierarchicalFE_
USE TetrahedronH1HierarchicalFE_Class, ONLY: &
  NewFE => TetrahedronH1HierarchicalFEPointer
USE TetrahedronH1LagrangeFE_Class, ONLY: &
  GeoFE_ => TetrahedronH1LagrangeFE_
USE TetrahedronH1LagrangeFE_Class, ONLY: &
  NewGeoFE => TetrahedronH1LagrangeFEPointer
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), PARAMETER :: box(3) = [2.0_DFP, 1.0_DFP, 3.0_DFP]
REAL(DFP), PARAMETER :: centroid(3) = [0.5_DFP, 0.25_DFP, 0.75_DFP]
! Area of each face, and its outward normal
REAL(DFP), PARAMETER :: areas(4) = [1.0_DFP, 3.0_DFP, 1.5_DFP, 3.5_DFP]
REAL(DFP), PARAMETER :: normals(3, 4) = RESHAPE([ &
                        0.0_DFP, 0.0_DFP, -1.0_DFP, &
                        0.0_DFP, -1.0_DFP, 0.0_DFP, &
                        -1.0_DFP, 0.0_DFP, 0.0_DFP, &
                        3.0_DFP / 7.0_DFP, 6.0_DFP / 7.0_DFP, &
                        2.0_DFP / 7.0_DFP], [3, 4])
TYPE(FE_), POINTER :: obj
TYPE(GeoFE_), POINTER :: geo
TYPE(ElemShapeData_) :: shapes, geoShapes, facets, geoFacets
TYPE(QuadraturePoint_) :: quad, facetQuad
REAL(DFP) :: xij(3, 4), wj(500)
INTEGER(I4B) :: n, ii, iface, q
LOGICAL :: isok

xij = 0.0_DFP
DO ii = 1, 3
  xij(ii, ii + 1) = box(ii)
END DO

obj => NewFE(order=3_I4B, nsd=3_I4B, quadratureOrder=[6_I4B])
geo => NewGeoFE(order=1_I4B, nsd=3_I4B, &
                ipType=TypeInterpolationOpt%Equidistance, &
                quadratureOrder=[6_I4B])

! Cell
CALL obj%GetQuadraturePoints(quad)
CALL obj%GetLocalElemShapeData(elemsd=shapes, quad=quad)
CALL geo%GetLocalElemShapeData(elemsd=geoShapes, quad=quad)
CALL obj%GetGlobalElemShapeData(elemsd=shapes, xij=xij, &
                                geoelemsd=geoShapes)
n = shapes%nips
wj(1:n) = shapes%ws(1:n) * shapes%js(1:n)

CALL OK(ABS(SUM(wj(1:n)) - 1.0_DFP) < tol, "cell: volume 1")
isok = .TRUE.
DO ii = 1, 3
  isok = isok .AND. &
         ABS(SUM(wj(1:n) * shapes%coord(ii, 1:n)) - centroid(ii)) < tol
END DO
CALL OK(isok, "cell: centroid (1/2, 1/4, 3/4)")
CALL OK(VertexMatch(shapes), "cell: vertex functions match the points")

isok = .TRUE.
DO ii = 1, 3
  DO q = 1, 3
    IF (ii .EQ. q) THEN
      isok = isok .AND. &
             MAXVAL(ABS(shapes%dNdXt(ii + 1, q, 1:n) - 1.0_DFP / box(ii))) &
             < tol
    ELSE
      isok = isok .AND. MAXVAL(ABS(shapes%dNdXt(ii + 1, q, 1:n))) < tol
    END IF
  END DO
END DO
CALL OK(isok, "cell: physical gradients of the vertex functions")

! Faces
DO iface = 1, 4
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

  CALL OK(ABS(SUM(facets%ws(1:n) * facets%js(1:n)) - areas(iface)) &
          < tol, "face "//ToString(iface)//": area")
  isok = .TRUE.
  DO q = 1, n
    isok = isok .AND. ALL(ABS(facets%normal(1:3, q) - normals(:, iface)) &
                          < tol)
  END DO
  CALL OK(isok, "face "//ToString(iface)//": unit outward normal")
  CALL OK(ALL(ABS(facets%coord(1:3, 1:n) - shapes%coord(1:3, 1:n)) &
              < tol), "face "//ToString(iface)//": same points as cell")
  CALL OK(VertexMatch(shapes), &
          "face "//ToString(iface)//": vertex functions")
END DO

CALL obj%DEALLOCATE()
CALL geo%DEALLOCATE()
DEALLOCATE (obj, geo)

CONTAINS

FUNCTION VertexMatch(sd) RESULT(ans)
  TYPE(ElemShapeData_), INTENT(IN) :: sd
  !! shape data with physical coordinates
  LOGICAL :: ans
  !! true if the vertex functions 2, 3, 4 equal x / 2, y and z / 3
  INTEGER(I4B) :: jj

  ans = .TRUE.
  DO jj = 1, 3
    ans = ans .AND. MAXVAL(ABS(sd%N(jj + 1, 1:sd%nips) &
                               - sd%coord(jj, 1:sd%nips) / box(jj))) < tol
  END DO
END FUNCTION VertexMatch

END PROGRAM main
