!> author: Vikas Sharma, Ph. D.
! date: 2026-10-29
! summary: Shape data on a physical hexahedron and on its faces
!
! The cell is the box [0, 2] x [0, 1] x [0, 3]. The solution is quadratic
! and the geometry is trilinear.
!
! - GetGlobalElemShapeData: the weights times the Jacobian add up to the
!   volume 6, and the physical gradients add up to 0.
! - GetLocalFacetElemShapeData and GetGlobalFacetElemShapeData: each face
!   has the area of its box side, and its unit normal points out of the
!   box.
!
! Changes:
!
! - 2026-12-18: checks the result of the implemented routines.

PROGRAM main
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: TypeInterpolationOpt
USE Display_Method, ONLY: ToString
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE HexahedronH1LagrangeFE_Class, ONLY: FE_ => HexahedronH1LagrangeFE_
USE HexahedronH1LagrangeFE_Class, ONLY: &
  NewFE => HexahedronH1LagrangeFEPointer
USE Test_Method, ONLY: OK
IMPLICIT NONE
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
! Area of each face, and its outward normal
REAL(DFP), PARAMETER :: areas(6) = [2.0_DFP, 2.0_DFP, 3.0_DFP, 3.0_DFP, &
                                    6.0_DFP, 6.0_DFP]
REAL(DFP), PARAMETER :: normals(3, 6) = RESHAPE([ &
                        0.0_DFP, 0.0_DFP, -1.0_DFP, &
                        0.0_DFP, 0.0_DFP, 1.0_DFP, &
                        -1.0_DFP, 0.0_DFP, 0.0_DFP, &
                        1.0_DFP, 0.0_DFP, 0.0_DFP, &
                        0.0_DFP, -1.0_DFP, 0.0_DFP, &
                        0.0_DFP, 1.0_DFP, 0.0_DFP], [3, 6])
TYPE(FE_), POINTER :: obj, geo
TYPE(ElemShapeData_) :: shapes, geoShapes, facets, geoFacets
TYPE(QuadraturePoint_) :: quad, facetQuad
REAL(DFP) :: xij(3, 8)
INTEGER(I4B) :: nips, iface, n, q
LOGICAL :: isok

xij(:, 1) = [0.0_DFP, 0.0_DFP, 0.0_DFP]
xij(:, 2) = [2.0_DFP, 0.0_DFP, 0.0_DFP]
xij(:, 3) = [2.0_DFP, 1.0_DFP, 0.0_DFP]
xij(:, 4) = [0.0_DFP, 1.0_DFP, 0.0_DFP]
xij(:, 5) = [0.0_DFP, 0.0_DFP, 3.0_DFP]
xij(:, 6) = [2.0_DFP, 0.0_DFP, 3.0_DFP]
xij(:, 7) = [2.0_DFP, 1.0_DFP, 3.0_DFP]
xij(:, 8) = [0.0_DFP, 1.0_DFP, 3.0_DFP]

obj => NewFE(order=2_I4B, nsd=3_I4B, &
             ipType=TypeInterpolationOpt%Equidistance, &
             quadratureOrder=[4_I4B])
geo => NewFE(order=1_I4B, nsd=3_I4B, &
             ipType=TypeInterpolationOpt%Equidistance, &
             quadratureOrder=[4_I4B])

! Cell
CALL obj%GetQuadraturePoints(quad)
CALL obj%GetLocalElemShapeData(elemsd=shapes, quad=quad)
CALL geo%GetLocalElemShapeData(elemsd=geoShapes, quad=quad)
CALL obj%GetGlobalElemShapeData(elemsd=shapes, xij=xij, &
                                geoelemsd=geoShapes)
nips = shapes%nips
CALL OK(ABS(SUM(shapes%ws(1:nips) * shapes%js(1:nips)) - 6.0_DFP) .LT. tol, &
        "cell: weights times Jacobian give the volume 6")
CALL OK(ALL(ABS(SUM(shapes%dNdXt(1:27, 1:3, 1:nips), DIM=1)) .LT. tol), &
        "cell: physical gradients add up to 0")

! Faces
DO iface = 1, 6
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
END DO

CALL obj%DEALLOCATE()
CALL geo%DEALLOCATE()
DEALLOCATE (obj, geo)
END PROGRAM main
