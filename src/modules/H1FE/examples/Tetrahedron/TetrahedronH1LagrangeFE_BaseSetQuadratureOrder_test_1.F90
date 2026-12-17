!> author: Vikas Sharma, Ph. D.
! date: 2026-10-29
! summary: Set the quadrature order of a tetrahedron element
!
! SetQuadratureOrder uses one order for all directions: the first of
! order(1), order1, order2 and order3 that is present.
!
! Changes:
!
! - 2026-12-17: checks the result of the implemented routine.

PROGRAM main
USE BaseType, ONLY: TypeInterpolationOpt
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE TetrahedronH1LagrangeFE_Class, ONLY: FE_ => TetrahedronH1LagrangeFE_
USE TetrahedronH1LagrangeFE_Class, ONLY: &
  NewFE => TetrahedronH1LagrangeFEPointer
USE TetrahedronInterpolationUtility, ONLY: QuadratureNumber_Tetrahedron
IMPLICIT NONE
TYPE(FE_), POINTER :: obj
INTEGER(I4B) :: orders(3)

obj => NewFE(order=1_I4B, nsd=3_I4B, &
             ipType=TypeInterpolationOpt%Equidistance, &
             quadratureOrder=[2_I4B])

CALL obj%SetQuadratureOrder(order=[5_I4B])
CALL obj%opt%GetParam(quadratureOrder=orders)
CALL OK(ALL(orders .EQ. 5_I4B), "order(1) in all directions")
CALL OK(obj%GetTotalQuadraturePoints() .EQ. &
        QuadratureNumber_Tetrahedron(order=5, quadType=0), &
        "Number of points of order 5")

CALL obj%SetQuadratureOrder(order2=7_I4B)
CALL obj%opt%GetParam(quadratureOrder=orders)
CALL OK(ALL(orders .EQ. 7_I4B), "order2 in all directions")

CALL obj%DEALLOCATE()
DEALLOCATE (obj)
END PROGRAM main
