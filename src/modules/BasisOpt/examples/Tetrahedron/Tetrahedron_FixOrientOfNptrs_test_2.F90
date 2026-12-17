!> author: Vikas Sharma, Ph. D.
! date: 2026-12-17
! summary: Tetrahedron_FixOrientOfNptrs reorders the face nodes at order 4
!
! A quartic tetrahedron has 35 nodes: 4 vertices, three nodes on each of
! the six edges (5-22), three nodes on each face (23-34) and one cell
! node (35). The three nodes of a face lie next to its three corners, in
! the order of the corners.
!
! nptrs holds the global DOFs in the order of the connectivity. After
! the call, entry j is the global DOF of local node j.
!
! Face 1 has rotation 1: its smallest global corner is the second one,
! and the corners follow cyclically. Its global DOFs 1, 2 and 3 sit at
! the local nodes 2, 3 and 1, so its entries 23, 24, 25 become 25, 23,
! 24. Face 3 has rotation 0 and is reflected. Its global DOFs sit at the
! local nodes 1, 3 and 2. Faces 2 and 4 keep their order.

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
INTEGER(I4B) :: nptrs(35), want(35), faceOrient(3, 4), ii

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(elemType=TypeElemNameOpt%Tetrahedron, nsd=3_I4B, &
                  baseContinuity="H1", baseInterpolation="Lagrange", &
                  order=4_I4B, ipType=TypeInterpolationOpt%Equidistance, &
                  quadratureIsHomogeneous=.TRUE., quadratureIsOrder=.TRUE., &
                  quadratureOrder=[8_I4B])

! Test 1: faces 1 and 3 reordered, edges unchanged
faceOrient(:, 1) = [1, 1, 0]
faceOrient(:, 2) = [0, 1, 0]
faceOrient(:, 3) = [0, -1, 0]
faceOrient(:, 4) = [0, 1, 0]
CALL obj%SetFaceOrientation(faceOrient=faceOrient, tFace=4_I4B)
nptrs = [(ii, ii=1, 35)]
want = nptrs
want(23:25) = [25, 23, 24]
want(29:31) = [29, 31, 30]
CALL obj%Tetrahedron_FixOrientOfNptrs(nptrs=nptrs, tsize=35_I4B)
CALL OK(ALL(nptrs .EQ. want), "faces 1 and 3 reordered")

! Test 2: edge 3 reversed as well
CALL obj%SetEdgeOrientation(edgeOrient=[1, 1, -1, 1, 1, 1], tEdge=6_I4B)
nptrs = [(ii, ii=1, 35)]
want(11:13) = [13, 12, 11]
CALL obj%Tetrahedron_FixOrientOfNptrs(nptrs=nptrs, tsize=35_I4B)
CALL OK(ALL(nptrs .EQ. want), "edge 3 and faces 1 and 3 reordered")

CALL obj%DEALLOCATE()
END PROGRAM main
