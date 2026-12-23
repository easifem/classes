!> author: Vikas Sharma, Ph. D.
! date: 2026-12-17
! summary: Cell and face shape data of TetrahedronH1LagrangeFE_
!
! A quadratic element on the unit tetrahedron with a linear geometry.
! The test maps the cell data, then the data of each face. Each face has
! six functions, its weights times the Jacobian give its area, and its
! normal points out of the cell.

PROGRAM main
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: TypeElemNameOpt
USE BaseType, ONLY: TypeInterpolationOpt
USE BaseType, ONLY: math => TypeMathOpt
USE Display_Method, ONLY: ToString
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE TetrahedronH1LagrangeFE_Class, ONLY: FE_ => TetrahedronH1LagrangeFE_
IMPLICIT NONE
REAL(DFP), PARAMETER :: tol = 1.0E-9_DFP
! Outward normals of the faces [1,3,2], [1,2,4], [1,4,3] and [2,3,4]
REAL(DFP), PARAMETER :: normals(3, 4) = RESHAPE([ &
                        0.0_DFP, 0.0_DFP, -1.0_DFP, &
                        0.0_DFP, -1.0_DFP, 0.0_DFP, &
                        -1.0_DFP, 0.0_DFP, 0.0_DFP, &
                        1.0_DFP, 1.0_DFP, 1.0_DFP], [3, 4])
REAL(DFP), PARAMETER :: areas(4) = [0.5_DFP, 0.5_DFP, 0.5_DFP, &
                                    0.8660254037844386_DFP]
TYPE(FE_) :: obj, geo
TYPE(ElemShapeData_) :: shapes, geoShapes, facets, geoFacets
TYPE(QuadraturePoint_) :: quad, facetQuad
REAL(DFP) :: xij(3, 4), nhat(3)
INTEGER(I4B) :: iface, n, q
CHARACTER(:), ALLOCATABLE :: msg
LOGICAL :: isok

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(elemType=TypeElemNameOpt%Tetrahedron, nsd=3_I4B, &
                  baseContinuity="H1", baseInterpolation="Lagrange", &
                  order=2_I4B, &
                  ipType=TypeInterpolationOpt%Equidistance, &
                  quadratureIsHomogeneous=.TRUE., &
                  quadratureIsOrder=.TRUE., quadratureOrder=[4_I4B])
CALL geo%Initiate(elemType=TypeElemNameOpt%Tetrahedron, nsd=3_I4B, &
                  baseContinuity="H1", baseInterpolation="Lagrange", &
                  order=1_I4B, &
                  ipType=TypeInterpolationOpt%Equidistance, &
                  quadratureIsHomogeneous=.TRUE., &
                  quadratureIsOrder=.TRUE., quadratureOrder=[4_I4B])

xij = 0.0_DFP
xij(1, 2) = 1.0_DFP
xij(2, 3) = 1.0_DFP
xij(3, 4) = 1.0_DFP

CALL obj%GetQuadraturePoints(quad)
CALL obj%GetLocalElemShapeData(elemsd=shapes, quad=quad)
CALL geo%GetLocalElemShapeData(elemsd=geoShapes, quad=quad)
CALL obj%GetGlobalElemShapeData(elemsd=shapes, xij=xij, geoelemsd=geoShapes)
n = shapes%nips
CALL OK(ABS(SUM(shapes%ws(1:n) * shapes%js(1:n)) - 1.0_DFP / 6.0_DFP) &
        .LT. tol, "cell: volume")

DO iface = 1, 4
  msg = "face "//ToString(iface)//": "
  CALL obj%GetFacetQuadraturePoints( &
    quad=quad, facetQuad=facetQuad, localFaceNumber=iface)
  CALL obj%GetLocalFacetElemShapeData( &
    elemsd=shapes, facetElemsd=facets, quad=quad, facetQuad=facetQuad, &
    localFaceNumber=iface)
  CALL geo%GetLocalFacetElemShapeData( &
    elemsd=geoShapes, facetElemsd=geoFacets, quad=quad, &
    facetQuad=facetQuad, localFaceNumber=iface)
  CALL obj%GetGlobalFacetElemShapeData( &
    elemsd=shapes, facetElemsd=facets, geoElemsd=geoShapes, &
    geoFacetElemsd=geoFacets, xij=xij, localFaceNumber=iface)
  n = facets%nips

  CALL OK(facets%nns .EQ. 6_I4B, msg//"six functions")
  CALL OK(ABS(SUM(facets%ws(1:n) * facets%js(1:n)) - areas(iface)) &
          .LT. tol, msg//"area")
  nhat = normals(:, iface) / NORM2(normals(:, iface))
  isok = .TRUE.
  DO q = 1, n
    isok = isok .AND. ALL(ABS(facets%normal(1:3, q) - nhat) .LT. tol)
  END DO
  CALL OK(isok, msg//"outward unit normal")
END DO

CALL obj%DEALLOCATE()
CALL geo%DEALLOCATE()
IF (ALLOCATED(msg)) DEALLOCATE (msg)
END PROGRAM main
