!> author: Vikas Sharma, Ph. D.
! date: 2026-10-29
! summary: Set the orders of a tetrahedron hierarchical element
!
! SetOrder sets the orders of the cell, the faces and the edges, and the
! number of DOFs.
!
! - `order` sets every order. Order p gives (p + 1)(p + 2)(p + 3) / 6
!   DOFs.
! - `anisoOrder` and `cellOrder` use only their first entry.
! - `faceOrder` and `edgeOrder` set separate orders. An order 5 cell has
!   56 DOFs. If face 1 has order 3 and edges 1, 2 and 4 have order 2, the
!   face loses 6 - 1 DOFs and each edge 4 - 1 DOFs, so 42 remain.
! - A face uses only row 1 of `faceOrder`.
!
! Changes:
!
! - 2026-12-19: checks the result of the implemented routine.

PROGRAM main
USE Display_Method, ONLY: ToString
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE TetrahedronH1HierarchicalFE_Class, ONLY: &
  FE_ => TetrahedronH1HierarchicalFE_
USE TetrahedronH1HierarchicalFE_Class, ONLY: &
  NewFE => TetrahedronH1HierarchicalFEPointer
IMPLICIT NONE
TYPE(FE_), POINTER :: obj
INTEGER(I4B) :: faceOrder(3, 4), edgeOrder(6), p, nrow, ncol, param

obj => NewFE(order=1_I4B, nsd=3_I4B, quadratureOrder=[2_I4B])
CALL OK(obj%opt%GetTotalDOF() .EQ. 4_I4B, "constructor, order 1: 4 DOFs")

DO p = 1, 6
  CALL obj%SetOrder(order=p)
  CALL OK(obj%opt%GetTotalDOF() .EQ. (p + 1) * (p + 2) * (p + 3) / 6, &
          "order "//ToString(p)//": number of DOFs")
END DO

CALL obj%SetOrder(anisoOrder=[4_I4B, 2_I4B])
CALL OK(obj%opt%GetTotalDOF() .EQ. 35_I4B, &
        "anisoOrder 4, 2: only the first entry, 35 DOFs")

! Faces and edges without their own order follow the cell
CALL obj%SetOrder(cellOrder=[3_I4B])
CALL OK(obj%opt%GetTotalDOF() .EQ. 20_I4B, "cellOrder 3: 20 DOFs")
CALL obj%opt%GetFaceOrder(ans=faceOrder, nrow=nrow, ncol=ncol)
CALL OK(ncol .EQ. 4 .AND. ALL(faceOrder(1, :) .EQ. 3), &
        "cellOrder 3: face orders")
CALL obj%opt%GetEdgeOrder(ans=edgeOrder, tsize=ncol)
CALL OK(ncol .EQ. 6 .AND. ALL(edgeOrder .EQ. 3), "cellOrder 3: edge orders")

! The cell takes cellOrder, the faces and edges take order
CALL obj%SetOrder(order=2_I4B, cellOrder=[5_I4B])
CALL OK(obj%opt%GetTotalDOF() .EQ. 14_I4B, &
        "cellOrder 5, order 2: 4 + 6 + 0 + 4 DOFs")

! Separate orders
faceOrder = 5
faceOrder(:, 1) = [3, 9, 9]
edgeOrder = 5
edgeOrder([1, 2, 4]) = 2
CALL obj%SetOrder(order=5_I4B, cellOrder=[5_I4B, 5_I4B, 5_I4B], &
                  faceOrder=faceOrder, edgeOrder=edgeOrder, tCell=3_I4B, &
                  tFace=4_I4B, tEdge=6_I4B, errCheck=.TRUE.)
CALL OK(obj%opt%GetTotalDOF() .EQ. 42_I4B, "separate orders: 42 DOFs")

! FixOrientOfNptrs reads this order; it must stay 0, so that the routine
! leaves the hierarchical DOFs alone
CALL obj%opt%GetParam(order=param)
CALL OK(param .EQ. 0_I4B, "the Lagrange order stays 0")

CALL obj%DEALLOCATE()
DEALLOCATE (obj)
END PROGRAM main
