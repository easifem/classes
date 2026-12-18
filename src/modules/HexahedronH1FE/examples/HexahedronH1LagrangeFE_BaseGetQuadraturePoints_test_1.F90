!> author: Vikas Sharma, Ph. D.
! date: 2026-10-29
! summary: Quadrature points of a hexahedron element
!
! GetQuadraturePoints of a HexahedronH1LagrangeFE_ returns the rule of
! its quadrature options. For order 3 it has the points of the tensor
! product rule of order 3 in each direction. The reference hexahedron
! is the biunit cube, so the weights add up to 8, and the rule
! integrates x**2 * y**2 * z**2 exactly: (2/3)**3 = 8/27.
!
! Changes:
!
! - 2026-12-18: checks the result of the implemented routine.

PROGRAM main
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: TypeElemNameOpt
USE BaseType, ONLY: TypeInterpolationOpt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE HexahedronH1LagrangeFE_Class, ONLY: FE_ => HexahedronH1LagrangeFE_
USE HexahedronInterpolationUtility, ONLY: QuadratureNumber_Hexahedron
USE QuadraturePoint_Method, ONLY: GetTotalQuadraturePoints
USE Test_Method, ONLY: OK
IMPLICIT NONE
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
INTEGER(I4B), PARAMETER :: gl = TypeInterpolationOpt%GaussLegendre
TYPE(FE_) :: obj
TYPE(QuadraturePoint_) :: quad
INTEGER(I4B) :: n

CALL obj%Initiate(elemType=TypeElemNameOpt%Hexahedron, nsd=3_I4B, &
                  baseContinuity="H1", baseInterpolation="Lagrange", &
                  ipType=TypeInterpolationOpt%Equidistance, order=1_I4B, &
                  quadratureIsHomogeneous=.TRUE., quadratureIsOrder=.TRUE., &
                  quadratureOrder=[3_I4B], quadratureType=[gl])

CALL obj%GetQuadraturePoints(quad)
n = GetTotalQuadraturePoints(quad)
CALL OK(quad%txi .EQ. 3_I4B, "Quadrature has three coordinates")
CALL OK(n .EQ. PRODUCT(QuadratureNumber_Hexahedron( &
                       p=3, q=3, r=3, quadType1=gl, quadType2=gl, &
                       quadType3=gl)), "Quadrature has the points of order 3")
CALL OK(n .EQ. obj%GetTotalQuadraturePoints(), &
        "Same count as GetTotalQuadraturePoints")
CALL OK(ABS(SUM(quad%points(4, 1:n)) - 8.0_DFP) .LT. tol, &
        "Weights add up to the volume of the biunit cube")
CALL OK(ABS(SUM(quad%points(4, 1:n) * quad%points(1, 1:n)**2 &
                * quad%points(2, 1:n)**2 * quad%points(3, 1:n)**2) &
            - 8.0_DFP / 27.0_DFP) .LT. tol, &
        "Integral of x**2 y**2 z**2")

CALL obj%DEALLOCATE()
END PROGRAM main
