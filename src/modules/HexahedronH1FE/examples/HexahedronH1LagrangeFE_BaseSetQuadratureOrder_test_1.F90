!> author: Vikas Sharma, Ph. D.
! date: 2026-10-29
! summary: Set the quadrature order of a hexahedron element
!
! SetQuadratureOrder sets the order of the quadrature rule in the three
! directions. One entry of `order` serves all directions. Two scalar
! arguments set their own directions; the third keeps its value.
!
! Changes:
!
! - 2026-12-18: checks the result of the implemented routine.

PROGRAM main
USE BaseType, ONLY: TypeElemNameOpt
USE BaseType, ONLY: TypeInterpolationOpt
USE GlobalData, ONLY: I4B
USE HexahedronH1LagrangeFE_Class, ONLY: FE_ => HexahedronH1LagrangeFE_
USE HexahedronInterpolationUtility, ONLY: QuadratureNumber_Hexahedron
USE Test_Method, ONLY: OK
IMPLICIT NONE
INTEGER(I4B), PARAMETER :: gl = TypeInterpolationOpt%GaussLegendre
TYPE(FE_) :: obj
INTEGER(I4B) :: orders(3)

CALL obj%Initiate(elemType=TypeElemNameOpt%Hexahedron, nsd=3_I4B, &
                  baseContinuity="H1", baseInterpolation="Lagrange", &
                  ipType=TypeInterpolationOpt%Equidistance, order=1_I4B, &
                  quadratureIsHomogeneous=.TRUE., quadratureIsOrder=.TRUE., &
                  quadratureOrder=[2_I4B], quadratureType=[gl])

CALL obj%SetQuadratureOrder(order=[5_I4B])
CALL obj%opt%GetParam(quadratureOrder=orders)
CALL OK(ALL(orders .EQ. 5_I4B), "order(1) in all directions")
CALL OK(obj%GetTotalQuadraturePoints() .EQ. &
        PRODUCT(QuadratureNumber_Hexahedron(p=5, q=5, r=5, quadType1=gl, &
                                            quadType2=gl, quadType3=gl)), &
        "Number of points of order 5")

CALL obj%SetQuadratureOrder(order1=3_I4B, order3=4_I4B)
CALL obj%opt%GetParam(quadratureOrder=orders)
CALL OK(ALL(orders .EQ. [3, 5, 4]), "order1 and order3 set their directions")
CALL OK(obj%GetTotalQuadraturePoints() .EQ. &
        PRODUCT(QuadratureNumber_Hexahedron(p=3, q=5, r=4, quadType1=gl, &
                                            quadType2=gl, quadType3=gl)), &
        "Number of points of orders 3, 5, 4")

CALL obj%DEALLOCATE()
END PROGRAM main
