!> author: Vikas Sharma, Ph. D.
! date: 2026-12-18
! summary: Quadrature points of a hexahedron through BasisOpt_
!
! Hexahedron_SetQuadratureOrder, Hexahedron_SetQuadratureType,
! Hexahedron_GetQuadraturePoints and Hexahedron_GetFacetQuadraturePoints
! pass the call to the quadrature options of BasisOpt_.
!
! The reference hexahedron is the biunit cube. The weights of the cell
! rule add up to its volume 8. The weights of a face rule add up to the
! area 4 of the biunit square.

PROGRAM main
USE BaseType, ONLY: TypeElemNameOpt
USE BaseType, ONLY: TypeInterpolationOpt
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: math => TypeMathOpt
USE BasisOpt_Class, ONLY: BasisOpt_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE HexahedronInterpolationUtility, ONLY: QuadratureNumber_Hexahedron
USE QuadraturePoint_Method, ONLY: GetTotalQuadraturePoints
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
INTEGER(I4B), PARAMETER :: gl = TypeInterpolationOpt%GaussLegendre
TYPE(BasisOpt_) :: obj
TYPE(QuadraturePoint_) :: quad, facetQuad
INTEGER(I4B) :: orders(3), types(3), n

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(elemType=TypeElemNameOpt%Hexahedron, nsd=3_I4B, &
                  baseContinuity="H1", baseInterpolation="Lagrange", &
                  order=1_I4B, ipType=TypeInterpolationOpt%Equidistance, &
                  quadratureIsHomogeneous=.TRUE., quadratureIsOrder=.TRUE., &
                  quadratureOrder=[2_I4B])

! Test 1: order and type
CALL obj%Hexahedron_SetQuadratureOrder(order=[2_I4B, 3_I4B, 4_I4B])
CALL obj%Hexahedron_SetQuadratureType(quadratureType=[gl])
CALL obj%GetParam(quadratureOrder=orders, quadratureType=types)
CALL OK(ALL(orders .EQ. [2, 3, 4]), "Hexahedron: quadrature orders 2, 3, 4")
CALL OK(ALL(types .EQ. gl), "Hexahedron: quadrature type")

! Test 2: cell rule
CALL obj%Hexahedron_GetQuadraturePoints(quad)
n = GetTotalQuadraturePoints(quad)
CALL OK(n .EQ. PRODUCT(QuadratureNumber_Hexahedron( &
                       p=2, q=3, r=4, quadType1=gl, quadType2=gl, &
                       quadType3=gl)), &
        "Hexahedron: number of points of orders 2, 3, 4")
CALL OK(n .EQ. obj%GetTotalQuadraturePoints(), &
        "Hexahedron: same count as GetTotalQuadraturePoints")
CALL OK(ABS(SUM(quad%points(4, 1:n)) - 8.0_DFP) .LT. tol, &
        "Hexahedron: weights add up to the volume 8")

! Test 3: face rule on face 4, x = 1
CALL obj%Hexahedron_SetQuadratureOrder(order3=2_I4B)
CALL obj%Hexahedron_GetFacetQuadraturePoints( &
  quad=quad, facetQuad=facetQuad, localFaceNumber=4_I4B)
n = GetTotalQuadraturePoints(facetQuad)
CALL OK(quad%txi .EQ. 3_I4B .AND. facetQuad%txi .EQ. 2_I4B, &
        "Hexahedron facet: txi")
CALL OK(GetTotalQuadraturePoints(quad) .EQ. n .AND. n .GT. 0, &
        "Hexahedron facet: count")
CALL OK(ALL(ABS(quad%points(1, 1:n) - 1.0_DFP) .LT. tol), &
        "Hexahedron facet: face 4 on x = 1")
CALL OK(ABS(SUM(facetQuad%points(3, 1:n)) - 4.0_DFP) .LT. tol, &
        "Hexahedron facet: weights add up to 4")

CALL obj%DEALLOCATE()
END PROGRAM main
