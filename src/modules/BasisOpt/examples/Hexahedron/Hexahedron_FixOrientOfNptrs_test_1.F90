!> author: Vikas Sharma, Ph. D.
! date: 2026-12-18
! summary: Hexahedron_FixOrientOfNptrs reverses the reversed edges
!
! A cubic hexahedron has 64 nodes: 8 vertices, then two nodes on each of
! the twelve edges (9-32), then the face and cell nodes. Edge k holds
! the nodes 8 + 2k - 1 and 8 + 2k.
!
! - Test 1: without edge orientation nothing changes.
! - Test 2: edges 2 and 7 reversed; their node pairs swap.
! - Test 3: orders (1, 3, 2). An edge along x has no interior node, along
!   y two and along z one. The edges 1-2, 1-4, 1-5, 2-3 hold the nodes
!   -, 9-10, 11, 12-13. Reversing edges 3 and 4 swaps 12 and 13 only.
! - Test 4: order 2 has one node per edge; nothing changes.

PROGRAM main
USE BaseType, ONLY: TypeElemNameOpt
USE BaseType, ONLY: TypeInterpolationOpt
USE BaseType, ONLY: math => TypeMathOpt
USE BasisOpt_Class, ONLY: BasisOpt_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE
TYPE(BasisOpt_) :: obj
INTEGER(I4B) :: nptrs(64), want(64), edgeOrient(12), ii

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(elemType=TypeElemNameOpt%Hexahedron, nsd=3_I4B, &
                  baseContinuity="H1", baseInterpolation="Lagrange", &
                  order=3_I4B, ipType=TypeInterpolationOpt%Equidistance, &
                  quadratureIsHomogeneous=.TRUE., quadratureIsOrder=.TRUE., &
                  quadratureOrder=[6_I4B])

! Test 1: no edge orientation, nothing changes
nptrs = [(ii, ii=1, 64)]
CALL obj%Hexahedron_FixOrientOfNptrs(nptrs=nptrs, tsize=64_I4B)
CALL OK(ALL(nptrs .EQ. [(ii, ii=1, 64)]), "no orientation: unchanged")

! Test 2: edges 2 and 7 reversed
edgeOrient = 1
edgeOrient(2) = -1
edgeOrient(7) = -1
CALL obj%SetEdgeOrientation(edgeOrient=edgeOrient, tEdge=12_I4B)
nptrs = [(ii, ii=1, 64)]
want = nptrs
want(11:12) = [12, 11]
want(21:22) = [22, 21]
CALL obj%Hexahedron_FixOrientOfNptrs(nptrs=nptrs, tsize=64_I4B)
CALL OK(ALL(nptrs .EQ. want), "edges 2 and 7 reversed")

! Test 3: orders 1, 3 and 2, edges 3 and 4 reversed
CALL obj%SetAnisotropicOrder(anisoOrder=[1_I4B, 3_I4B, 2_I4B])
edgeOrient = 1
edgeOrient(3) = -1
edgeOrient(4) = -1
CALL obj%SetEdgeOrientation(edgeOrient=edgeOrient, tEdge=12_I4B)
nptrs = [(ii, ii=1, 64)]
want = nptrs
want(12:13) = [13, 12]
CALL obj%Hexahedron_FixOrientOfNptrs(nptrs=nptrs, tsize=24_I4B)
CALL OK(ALL(nptrs .EQ. want), "orders 1, 3, 2: only edge 4 changes")

! Test 4: order 2 has one node per edge, nothing changes
CALL obj%SetIsotropicOrder(order=2_I4B)
nptrs = [(ii, ii=1, 64)]
CALL obj%Hexahedron_FixOrientOfNptrs(nptrs=nptrs, tsize=27_I4B)
CALL OK(ALL(nptrs .EQ. [(ii, ii=1, 64)]), "order 2: unchanged")

CALL obj%DEALLOCATE()
END PROGRAM main
