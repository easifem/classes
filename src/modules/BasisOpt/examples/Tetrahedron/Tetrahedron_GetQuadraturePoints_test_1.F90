!> author: Vikas Sharma, Ph. D.
! date: 2026-12-17
! summary: Quadrature points of a tetrahedron through BasisOpt_
!
! Tetrahedron_SetQuadratureOrder, Tetrahedron_SetQuadratureType,
! Tetrahedron_GetQuadraturePoints and Tetrahedron_GetFacetQuadraturePoints
! pass the call to the quadrature options of BasisOpt_.
!
! The weights of the cell rule add up to the volume of the reference
! tetrahedron. The weights of a face rule add up to the area of the
! reference triangle of the same domain.

PROGRAM main
USE BaseType, ONLY: TypeElemNameOpt
USE BaseType, ONLY: TypeInterpolationOpt
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: math => TypeMathOpt
USE BasisOpt_Class, ONLY: BasisOpt_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE QuadraturePoint_Method, ONLY: GetTotalQuadraturePoints
USE Test_Method, ONLY: OK
USE TetrahedronInterpolationUtility, ONLY: QuadratureNumber_Tetrahedron
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
TYPE(BasisOpt_) :: obj
TYPE(QuadraturePoint_) :: quad, facetQuad
REAL(DFP) :: coord(3, 8), a(3), b(3), c(3), volume
INTEGER(I4B) :: orders(3), types(3), n, nrow, ncol

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(elemType=TypeElemNameOpt%Tetrahedron, nsd=3_I4B, &
                  baseContinuity="H1", baseInterpolation="Lagrange", &
                  order=1_I4B, ipType=TypeInterpolationOpt%Equidistance, &
                  quadratureIsHomogeneous=.TRUE., quadratureIsOrder=.TRUE., &
                  quadratureOrder=[2_I4B])

! Test 1: order and type
CALL obj%Tetrahedron_SetQuadratureOrder(order=6_I4B)
CALL obj%Tetrahedron_SetQuadratureType( &
  quadratureType=TypeInterpolationOpt%GaussLegendre)
CALL obj%GetParam(quadratureOrder=orders, quadratureType=types)
CALL OK(ALL(orders .EQ. 6_I4B), "Tetrahedron: quadrature order 6")
CALL OK(ALL(types .EQ. TypeInterpolationOpt%GaussLegendre), &
        "Tetrahedron: quadrature type")

! Test 2: cell rule
CALL obj%Tetrahedron_GetQuadraturePoints(quad)
n = GetTotalQuadraturePoints(quad)
CALL OK(n .EQ. QuadratureNumber_Tetrahedron(order=6, quadType=types(1)), &
        "Tetrahedron: number of points of order 6")
CALL OK(n .EQ. obj%GetTotalQuadraturePoints(), &
        "Tetrahedron: same count as GetTotalQuadraturePoints")

CALL obj%GetRefElemCoord(ans=coord, nrow=nrow, ncol=ncol)
a = coord(:, 2) - coord(:, 1)
b = coord(:, 3) - coord(:, 1)
c = coord(:, 4) - coord(:, 1)
volume = ABS(a(1) * (b(2) * c(3) - b(3) * c(2)) &
             - a(2) * (b(1) * c(3) - b(3) * c(1)) &
             + a(3) * (b(1) * c(2) - b(2) * c(1))) / 6.0_DFP
CALL OK(ABS(SUM(quad%points(4, 1:n)) - volume) .LT. tol, &
        "Tetrahedron: weights add up to the volume")

! Test 3: face rule
CALL obj%Tetrahedron_GetFacetQuadraturePoints( &
  quad=quad, facetQuad=facetQuad, localFaceNumber=4_I4B)
CALL OK(quad%txi .EQ. 3_I4B .AND. facetQuad%txi .EQ. 2_I4B, &
        "Tetrahedron facet: txi")
CALL OK(GetTotalQuadraturePoints(quad) .EQ. &
        GetTotalQuadraturePoints(facetQuad), "Tetrahedron facet: count")
CALL OK(GetTotalQuadraturePoints(facetQuad) .GT. 0_I4B, &
        "Tetrahedron facet: points")

CALL obj%DEALLOCATE()
END PROGRAM main
