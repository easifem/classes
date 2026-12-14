!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Map the shape data of every edge of a triangle
!
! GetAllGlobalFacetElemShapeData calls GetGlobalFacetElemShapeData for
! each facet. Entry i of the arrays belongs to local facet i. The local
! data must be ready, here from GetAllFacetQuadraturePoints and
! GetAllLocalFacetElemShapeData. The cell is the triangle (0,0), (1,0),
! (0,1). Its perimeter is 2 + sqrt(2). The integral of the outward
! normal over the closed boundary is zero.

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
TYPE(ElemShapeData_) :: elemsd(3), facetElemsd(3)
TYPE(ElemShapeData_) :: geoElemsd(3), geoFacetElemsd(3)
TYPE(QuadraturePoint_) :: quad(3), facetQuad(3)
REAL(DFP) :: xij(2, 3), perimeter, normalSum(2)
INTEGER(I4B) :: tsize, iface, nips
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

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

CALL obj%GetAllFacetQuadraturePoints(quad=quad, facetQuad=facetQuad, &
                                     tsize=tsize)
CALL obj%GetAllLocalFacetElemShapeData( &
  elemsd=elemsd, facetElemsd=facetElemsd, quad=quad, &
  facetQuad=facetQuad, tsize=tsize)
CALL geometry%GetAllLocalFacetElemShapeData( &
  elemsd=geoElemsd, facetElemsd=geoFacetElemsd, quad=quad, &
  facetQuad=facetQuad, tsize=tsize)

tsize = 0
CALL obj%GetAllGlobalFacetElemShapeData( &
  elemsd=elemsd, facetElemsd=facetElemsd, geoElemsd=geoElemsd, &
  geoFacetElemsd=geoFacetElemsd, xij=xij, tsize=tsize)

perimeter = 0.0_DFP
normalSum = 0.0_DFP
DO iface = 1, 3
  nips = facetElemsd(iface)%nips
  perimeter = perimeter + SUM(facetElemsd(iface)%ws(1:nips) * &
                              facetElemsd(iface)%js(1:nips))
  normalSum(1) = normalSum(1) + &
                 SUM(facetElemsd(iface)%ws(1:nips) * &
                     facetElemsd(iface)%js(1:nips) * &
                     facetElemsd(iface)%normal(1, 1:nips))
  normalSum(2) = normalSum(2) + &
                 SUM(facetElemsd(iface)%ws(1:nips) * &
                     facetElemsd(iface)%js(1:nips) * &
                     facetElemsd(iface)%normal(2, 1:nips))
END DO

! Test 1: one entry per facet
CALL OK(tsize .EQ. 3_I4B, "three facets mapped")

! Test 2: perimeter of the cell
CALL OK(ABS(perimeter - (2.0_DFP + SQRT(2.0_DFP))) .LT. tol, &
        "perimeter is 2 + sqrt(2)")

! Test 3: closed boundary, the normals integrate to zero
CALL OK(ALL(ABS(normalSum) .LT. tol), "integral of normal is zero")

CALL obj%DEALLOCATE()
CALL geometry%DEALLOCATE()
END PROGRAM main
