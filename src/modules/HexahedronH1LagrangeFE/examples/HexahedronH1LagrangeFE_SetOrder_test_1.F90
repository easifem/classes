!> author: Vikas Sharma, Ph. D.
! date: 2026-10-29
! summary: Set the orders of a hexahedron Lagrange element
!
! SetOrder sets the orders p, q and r and the number of DOFs
! (p + 1)(q + 1)(r + 1).
!
! - `order` sets every direction.
! - `anisoOrder` sets one order per direction; a shorter array repeats
!   its last entry.
! - `cellOrder` is used if the other two are absent.
!
! Changes:
!
! - 2026-12-18: checks the result of the implemented routine.

PROGRAM main
USE BaseType, ONLY: TypeElemNameOpt
USE BaseType, ONLY: TypeInterpolationOpt
USE GlobalData, ONLY: I4B
USE HexahedronH1LagrangeFE_Class, ONLY: FE_ => HexahedronH1LagrangeFE_
USE Test_Method, ONLY: OK
IMPLICIT NONE
TYPE(FE_) :: obj

CALL obj%Initiate(elemType=TypeElemNameOpt%Hexahedron, nsd=3_I4B, &
                  baseContinuity="H1", baseInterpolation="Lagrange", &
                  ipType=TypeInterpolationOpt%Equidistance, order=1_I4B, &
                  quadratureIsHomogeneous=.TRUE., quadratureIsOrder=.TRUE., &
                  quadratureOrder=[2_I4B])

CALL obj%SetOrder(order=2_I4B)
CALL OK(obj%opt%GetTotalDOF() .EQ. 27_I4B, "order 2: 27 DOFs")

CALL obj%SetOrder(anisoOrder=[1_I4B, 2_I4B, 3_I4B])
CALL OK(obj%opt%GetTotalDOF() .EQ. 24_I4B, "orders 1, 2, 3: 24 DOFs")

CALL obj%SetOrder(anisoOrder=[1_I4B, 2_I4B])
CALL OK(obj%opt%GetTotalDOF() .EQ. 18_I4B, &
        "orders 1, 2: the last entry repeats, 18 DOFs")

CALL obj%SetOrder(cellOrder=[3_I4B])
CALL OK(obj%opt%GetTotalDOF() .EQ. 64_I4B, "cellOrder 3: 64 DOFs")

CALL obj%DEALLOCATE()
END PROGRAM main
