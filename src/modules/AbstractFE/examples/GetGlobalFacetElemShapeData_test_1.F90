!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Map the shape data of each edge to a physical triangle
!
! GetGlobalFacetElemShapeData is implemented by the child class. It maps
! the local cell and edge shape data to the physical cell xij. It also
! sets the unit outward normal of the edge. The cell is the triangle
! (0,0), (1,0), (0,1). The edge lengths are 1, sqrt(2) and 1. The
! outward normals are (0,-1), (1,1)/sqrt(2) and (-1,0).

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
USE TriangleH1LagrangeFE_Class, ONLY: TriangleH1LagrangeFE_
IMPLICIT NONE
TYPE(TriangleH1LagrangeFE_) :: obj
TYPE(TriangleH1LagrangeFE_) :: geometry
TYPE(ElemShapeData_) :: elemsd, facetElemsd, geoElemsd, geoFacetElemsd
TYPE(QuadraturePoint_) :: quad, facetQuad
REAL(DFP) :: xij(2, 3), lengths(3), normals(2, 3)
INTEGER(I4B) :: iface, nips
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
LOGICAL :: isLength, isOnEdge, isTraceOnEdge, isNormal

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(elemType=TypeElemNameOpt%Triangle, nsd=2_I4B, &
                  baseContinuity="H1", baseInterpolation="Lagrange", &
                  order=1_I4B, ipType=TypeInterpolationOpt%Equidistance, &
                  quadratureIsHomogeneous=.TRUE., &
                  quadratureIsOrder=.TRUE., quadratureOrder=[4_I4B])
CALL geometry%Copy(obj)

xij(:, 1) = [0.0_DFP, 0.0_DFP]
xij(:, 2) = [1.0_DFP, 0.0_DFP]
xij(:, 3) = [0.0_DFP, 1.0_DFP]

lengths = [1.0_DFP, SQRT(2.0_DFP), 1.0_DFP]
normals(:, 1) = [0.0_DFP, -1.0_DFP]
normals(:, 2) = [1.0_DFP, 1.0_DFP] / SQRT(2.0_DFP)
normals(:, 3) = [-1.0_DFP, 0.0_DFP]

isLength = .TRUE.
isOnEdge = .TRUE.
isTraceOnEdge = .TRUE.
isNormal = .TRUE.

DO iface = 1, 3
  CALL obj%GetFacetQuadraturePoints(quad=quad, facetQuad=facetQuad, &
                                    localFaceNumber=iface)
  CALL obj%GetLocalFacetElemShapeData( &
    elemsd=elemsd, facetElemsd=facetElemsd, quad=quad, &
    facetQuad=facetQuad, localFaceNumber=iface)
  CALL geometry%GetLocalFacetElemShapeData( &
    elemsd=geoElemsd, facetElemsd=geoFacetElemsd, quad=quad, &
    facetQuad=facetQuad, localFaceNumber=iface)

  CALL obj%GetGlobalFacetElemShapeData( &
    elemsd=elemsd, facetElemsd=facetElemsd, localFaceNumber=iface, &
    geoElemsd=geoElemsd, geoFacetElemsd=geoFacetElemsd, xij=xij)

  nips = facetElemsd%nips
  isLength = isLength .AND. &
             ABS(SUM(facetElemsd%ws(1:nips) * facetElemsd%js(1:nips)) - &
                 lengths(iface)) .LT. tol
  isOnEdge = isOnEdge .AND. &
             onEdge(iface, facetElemsd%coord(1:2, 1:nips))
  isTraceOnEdge = isTraceOnEdge .AND. &
                  onEdge(iface, elemsd%coord(1:2, 1:elemsd%nips))
  isNormal = isNormal .AND. &
             ALL(ABS(facetElemsd%normal(1, 1:nips) - normals(1, iface)) &
                 .LT. tol) .AND. &
             ALL(ABS(facetElemsd%normal(2, 1:nips) - normals(2, iface)) &
                 .LT. tol)
END DO

! Test 1: sum of ws * js is the edge length
CALL OK(isLength, "edge lengths")

! Test 2: edge points lie on the physical edge
CALL OK(isOnEdge, "facet points on the edge")

! Test 3: cell trace points lie on the physical edge
CALL OK(isTraceOnEdge, "cell trace points on the edge")

! Test 4: unit outward normals
CALL OK(isNormal, "unit outward normals")

CALL obj%DEALLOCATE()
CALL geometry%DEALLOCATE()

CONTAINS

!> Return true if all points x(1:2, :) lie on edge iedge of the cell
!> (0,0), (1,0), (0,1).
FUNCTION onEdge(iedge, x) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: iedge
  REAL(DFP), INTENT(IN) :: x(:, :)
  LOGICAL :: ans
  SELECT CASE (iedge)
  CASE (1)
    ans = ALL(ABS(x(2, :)) .LT. tol)
  CASE (2)
    ans = ALL(ABS(x(1, :) + x(2, :) - 1.0_DFP) .LT. tol)
  CASE DEFAULT
    ans = ALL(ABS(x(1, :)) .LT. tol)
  END SELECT
END FUNCTION onEdge

END PROGRAM main
