!> author: Vikas Sharma, Ph. D.
! date: 2026-10-29
! summary: Set the quadrature type of a hexahedron element
!
! SetQuadratureType sets the type of the quadrature rule in the three
! directions. One entry of `quadratureType` serves all directions. On
! homogeneous options one scalar argument also serves all directions.
! Three entries set one type per direction.
!
! Changes:
!
! - 2026-12-18: checks the result of the implemented routine.

PROGRAM main
USE BaseType, ONLY: TypeElemNameOpt
USE BaseType, ONLY: TypeInterpolationOpt
USE BaseType, ONLY: qp => TypeQuadratureOpt
USE GlobalData, ONLY: I4B
USE HexahedronH1LagrangeFE_Class, ONLY: FE_ => HexahedronH1LagrangeFE_
USE HexahedronInterpolationUtility, ONLY: QuadratureNumber_Hexahedron
USE Test_Method, ONLY: OK
IMPLICIT NONE
INTEGER(I4B), PARAMETER :: gl = qp%GaussLegendre
INTEGER(I4B), PARAMETER :: gll = qp%GaussLegendreLobatto
TYPE(FE_) :: obj
INTEGER(I4B) :: types(3)

CALL obj%Initiate(elemType=TypeElemNameOpt%Hexahedron, nsd=3_I4B, &
                  baseContinuity="H1", baseInterpolation="Lagrange", &
                  ipType=TypeInterpolationOpt%Equidistance, order=1_I4B, &
                  quadratureIsHomogeneous=.TRUE., quadratureIsOrder=.TRUE., &
                  quadratureOrder=[3_I4B])

CALL obj%SetQuadratureType(quadratureType=[gll])
CALL obj%opt%GetParam(quadratureType=types)
CALL OK(ALL(types .EQ. gll), "quadratureType(1) in all directions")

CALL obj%SetQuadratureType(quadratureType3=gl)
CALL obj%opt%GetParam(quadratureType=types)
CALL OK(ALL(types .EQ. gl), "quadratureType3 in all directions")

CALL obj%SetQuadratureType(quadratureType=[gl, gll, gl])
CALL obj%opt%GetParam(quadratureType=types)
CALL OK(ALL(types .EQ. [gl, gll, gl]), "One type per direction")
CALL OK(obj%GetTotalQuadraturePoints() .EQ. &
        PRODUCT(QuadratureNumber_Hexahedron(p=3, q=3, r=3, quadType1=gl, &
                                            quadType2=gll, quadType3=gl)), &
        "Number of points of the mixed types")

CALL obj%DEALLOCATE()
END PROGRAM main
