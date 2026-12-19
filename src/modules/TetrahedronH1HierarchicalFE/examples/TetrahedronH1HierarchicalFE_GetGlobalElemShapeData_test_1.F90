!> author: Vikas Sharma, Ph. D.
! date: 2026-10-29
! summary: Shape data on a physical tetrahedron and on its faces
!
! The cell has the vertices (0,0,0), (2,0,0), (0,1,0) and (0,0,3). The
! solution has order 4 and the geometry is linear.
!
! - GetGlobalElemShapeData: the weights times the Jacobian add up to the
!   volume 1. The physical gradients of the vertex functions add up to 0,
!   and each physical derivative is the reference one times the scale of
!   its direction.
! - GetLocalFacetElemShapeData and GetGlobalFacetElemShapeData: each face
!   has its exact area, and its unit normal points out of the cell. The
!   slanted face 4 has the area 7 / 2 and the normal (3, 6, 2) / 7.
!
! Changes:
!
! - 2026-12-19: checks the result of the implemented routines.

PROGRAM main
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: QuadraturePoint_
USE Display_Method, ONLY: ToString
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE TetrahedronH1HierarchicalFE_Class, ONLY: &
  FE_ => TetrahedronH1HierarchicalFE_
USE TetrahedronH1HierarchicalFE_Class, ONLY: &
  NewFE => TetrahedronH1HierarchicalFEPointer
IMPLICIT NONE
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), PARAMETER :: box(3) = [2.0_DFP, 1.0_DFP, 3.0_DFP]
! Area of each face, and its outward normal
REAL(DFP), PARAMETER :: areas(4) = [1.0_DFP, 3.0_DFP, 1.5_DFP, 3.5_DFP]
REAL(DFP), PARAMETER :: normals(3, 4) = RESHAPE([ &
                        0.0_DFP, 0.0_DFP, -1.0_DFP, &
                        0.0_DFP, -1.0_DFP, 0.0_DFP, &
                        -1.0_DFP, 0.0_DFP, 0.0_DFP, &
                        3.0_DFP / 7.0_DFP, 6.0_DFP / 7.0_DFP, &
                        2.0_DFP / 7.0_DFP], [3, 4])
TYPE(FE_), POINTER :: obj, geo
TYPE(ElemShapeData_) :: shapes, geoShapes, facets, geoFacets
TYPE(QuadraturePoint_) :: quad, facetQuad
REAL(DFP) :: xij(3, 4), corner(3, 4), side
INTEGER(I4B) :: nips, iface, ii, jj, n, q
LOGICAL :: isok

xij = 0.0_DFP
DO ii = 1, 3
  xij(ii, ii + 1) = box(ii)
END DO

obj => NewFE(order=4_I4B, nsd=3_I4B, quadratureOrder=[4_I4B])
geo => NewFE(order=1_I4B, nsd=3_I4B, quadratureOrder=[4_I4B])

CALL obj%opt%GetRefElemCoord(ans=corner, nrow=ii, ncol=jj)
side = corner(1, 2) - corner(1, 1)

! Cell
CALL obj%GetQuadraturePoints(quad)
CALL obj%GetLocalElemShapeData(elemsd=shapes, quad=quad)
CALL geo%GetLocalElemShapeData(elemsd=geoShapes, quad=quad)
CALL obj%GetGlobalElemShapeData(elemsd=shapes, xij=xij, &
                                geoelemsd=geoShapes)
nips = shapes%nips
CALL OK(shapes%nns .EQ. 35_I4B, "cell: 35 functions")
CALL OK(ABS(SUM(shapes%ws(1:nips) * shapes%js(1:nips)) - 1.0_DFP) .LT. tol, &
        "cell: weights times Jacobian give the volume 1")
CALL OK(ALL(ABS(SUM(shapes%dNdXt(1:4, 1:3, 1:nips), DIM=1)) .LT. tol), &
        "cell: physical gradients add up to 0")
isok = .TRUE.
DO q = 1, 3
  isok = isok .AND. ALL(ABS(shapes%dNdXt(1:35, q, 1:nips) - side / box(q) &
                            * shapes%dNdXi(1:35, q, 1:nips)) .LT. tol)
END DO
CALL OK(isok, "cell: physical derivatives of all functions")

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
          .LT. tol, "face "//ToString(iface)//": area")
  isok = .TRUE.
  DO q = 1, n
    isok = isok .AND. ALL(ABS(facets%normal(1:3, q) - normals(:, iface)) &
                          .LT. tol)
  END DO
  CALL OK(isok, "face "//ToString(iface)//": unit outward normal")
  CALL OK(ALL(ABS(facets%coord(1:3, 1:n) - shapes%coord(1:3, 1:n)) &
              .LT. tol), "face "//ToString(iface)//": same points as cell")
END DO

CALL obj%DEALLOCATE()
CALL geo%DEALLOCATE()
DEALLOCATE (obj, geo)
END PROGRAM main
