!> author: Vikas Sharma, Ph. D.
! date: 2026-10-29
! summary: Allocate and initiate a hexahedron Lagrange element
!
! HexahedronH1LagrangeFEPointer with an order allocates and initiates the
! element. A quadratic hexahedron has 3**3 = 27 DOFs, and the quadrature
! rule has the given order in every direction.
!
! Changes:
!
! - 2026-12-18: checks the result of the implemented routine; a
!   quadratic hexahedron has 27 DOFs, not 9.

PROGRAM main
USE BaseType, ONLY: TypeInterpolationOpt
USE GlobalData, ONLY: I4B
USE HexahedronH1LagrangeFE_Class, ONLY: FE_ => HexahedronH1LagrangeFE_
USE HexahedronH1LagrangeFE_Class, ONLY: &
  NewFE => HexahedronH1LagrangeFEPointer
USE Test_Method, ONLY: OK
IMPLICIT NONE
TYPE(FE_), POINTER :: ptr
INTEGER(I4B) :: orders(3)

ptr => NewFE(order=2_I4B, nsd=3_I4B, &
             ipType=TypeInterpolationOpt%Equidistance, &
             quadratureOrder=[6_I4B])
CALL OK(ASSOCIATED(ptr), "Configured constructor allocates a target")
CALL OK(ptr%isInit, "Target is initialized")
CALL OK(ptr%opt%GetTotalDOF() .EQ. 27_I4B, &
        "A quadratic hexahedron has 27 DOFs")
CALL ptr%opt%GetParam(quadratureOrder=orders)
CALL OK(ALL(orders .EQ. 6_I4B), "Quadrature order 6 in every direction")
CALL ptr%DEALLOCATE()
DEALLOCATE (ptr)
END PROGRAM main
