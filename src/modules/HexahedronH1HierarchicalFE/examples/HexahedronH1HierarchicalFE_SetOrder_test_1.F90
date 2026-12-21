!> author: Vikas Sharma, Ph. D.
! date: 2026-10-29
! summary: Set the orders of a hexahedron hierarchical element
!
! SetOrder sets the orders of the cell, the faces and the edges, and the
! number of DOFs.
!
! - `order` sets every order. Order p gives (p + 1)**3 DOFs.
! - `anisoOrder` sets one order per direction; a shorter array repeats
!   its last entry. Each face and edge takes the order of the cell
!   direction it follows.
! - `cellOrder` alone works like `anisoOrder`.
! - `faceOrder` and `edgeOrder` set separate orders. An order 3 cell with
!   one face and its four edges of order 2 has 57 DOFs. An order 3 cell
!   with one face of orders (2, 4) has 64 - 4 + 3 = 63 DOFs.
!
! Changes:
!
! - 2026-12-19: checks the result of the implemented routine.

PROGRAM main
USE GlobalData, ONLY: I4B
USE HexahedronH1HierarchicalFE_Class, ONLY: &
  FE_ => HexahedronH1HierarchicalFE_
USE HexahedronH1HierarchicalFE_Class, ONLY: &
  NewFE => HexahedronH1HierarchicalFEPointer
USE HexahedronInterpolationUtility, ONLY: EdgeConnectivity_Hexahedron
USE HexahedronInterpolationUtility, ONLY: FacetConnectivity_Hexahedron
USE Test_Method, ONLY: OK
IMPLICIT NONE
! Corners of the reference hexahedron
INTEGER(I4B), PARAMETER :: corner(3, 8) = RESHAPE([ &
                           -1, -1, -1, 1, -1, -1, 1, 1, -1, -1, 1, -1, &
                           -1, -1, 1, 1, -1, 1, 1, 1, 1, -1, 1, 1], [3, 8])
INTEGER(I4B), PARAMETER :: ord(3) = [1_I4B, 2_I4B, 3_I4B]
TYPE(FE_), POINTER :: obj
INTEGER(I4B) :: faceOrder(3, 6), edgeOrder(12), faceCon(4, 6), &
                edgeCon(2, 12), ii, nrow, ncol, param
LOGICAL :: isok

obj => NewFE(order=1_I4B, nsd=3_I4B, quadratureOrder=[2_I4B])
CALL OK(obj%opt%GetTotalDOF() .EQ. 8_I4B, "order 1: 8 DOFs")

CALL obj%SetOrder(order=2_I4B)
CALL OK(obj%opt%GetTotalDOF() .EQ. 27_I4B, "order 2: 27 DOFs")

CALL obj%SetOrder(anisoOrder=[1_I4B, 2_I4B])
CALL OK(obj%opt%GetTotalDOF() .EQ. 18_I4B, &
        "orders 1, 2: the last entry repeats, 18 DOFs")

CALL obj%SetOrder(cellOrder=[3_I4B])
CALL OK(obj%opt%GetTotalDOF() .EQ. 64_I4B, "cellOrder 3: 64 DOFs")

! Faces and edges follow the cell directions
CALL obj%SetOrder(anisoOrder=ord)
CALL OK(obj%opt%GetTotalDOF() .EQ. 24_I4B, "orders 1, 2, 3: 24 DOFs")

faceCon = FacetConnectivity_Hexahedron("Hierarchy", "H1")
edgeCon = EdgeConnectivity_Hexahedron("Hierarchy", "H1")
CALL obj%opt%GetFaceOrder(ans=faceOrder, nrow=nrow, ncol=ncol)
isok = ncol .EQ. 6
DO ii = 1, 6
  isok = isok .AND. faceOrder(1, ii) .EQ. &
         ord(AxisOf(faceCon(1, ii), faceCon(2, ii)))
  isok = isok .AND. faceOrder(2, ii) .EQ. &
         ord(AxisOf(faceCon(1, ii), faceCon(4, ii)))
END DO
CALL OK(isok, "orders 1, 2, 3: face orders")

CALL obj%opt%GetEdgeOrder(ans=edgeOrder, tsize=ncol)
isok = ncol .EQ. 12
DO ii = 1, 12
  isok = isok .AND. edgeOrder(ii) .EQ. &
         ord(AxisOf(edgeCon(1, ii), edgeCon(2, ii)))
END DO
CALL OK(isok, "orders 1, 2, 3: edge orders")

! Separate orders
faceOrder = 3
faceOrder(:, 4) = 2
edgeOrder = 3
edgeOrder([4, 5, 7, 11]) = 2
CALL obj%SetOrder(order=3_I4B, cellOrder=[3_I4B, 3_I4B, 3_I4B], &
                  faceOrder=faceOrder, edgeOrder=edgeOrder, tCell=3_I4B, &
                  tFace=6_I4B, tEdge=12_I4B, errCheck=.TRUE.)
CALL OK(obj%opt%GetTotalDOF() .EQ. 57_I4B, "one face of order 2: 57 DOFs")

faceOrder = 3
faceOrder(1:2, 1) = [2_I4B, 4_I4B]
CALL obj%SetOrder(order=3_I4B, faceOrder=faceOrder)
CALL OK(obj%opt%GetTotalDOF() .EQ. 63_I4B, "one face (2, 4): 63 DOFs")

! FixOrientOfNptrs reads this order; it must stay 0, so that the routine
! leaves the hierarchical DOFs alone
CALL obj%opt%GetParam(order=param)
CALL OK(param .EQ. 0_I4B, "the Lagrange order stays 0")

CALL obj%DEALLOCATE()
DEALLOCATE (obj)

CONTAINS

! Cell direction of the edge between two corners
PURE FUNCTION AxisOf(v1, v2) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: v1, v2
  INTEGER(I4B) :: ans
  ans = MAXLOC(ABS(corner(:, v1) - corner(:, v2)), 1)
END FUNCTION AxisOf

END PROGRAM main
