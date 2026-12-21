!> author: Vikas Sharma, Ph. D.
! date: 2026-12-19
! summary: Hexahedron_FixOrientOfNptrs reorders the face nodes
!
! A cubic hexahedron has 64 nodes: 8 vertices, two nodes on each of the
! twelve edges (9-32), four nodes on each face (33-56) and eight cell
! nodes. The four nodes of a face lie next to its four corners, in the
! order of the corners.
!
! nptrs holds the global DOFs in the order of the connectivity. After
! the call, entry j is the global DOF of local node j.
!
! - Test 1: face 1 is transposed. Its global DOFs 1 to 4 sit at the local
!   nodes 1, 4, 3 and 2. Face 2 is rotated, with the smallest global
!   vertex at corner 2 and the next one at corner 3. Its DOFs sit at the
!   local nodes 2, 3, 4 and 1, so 37-40 become 40, 37, 38, 39. Face 6 has
!   direction 1 reversed; its DOFs sit at 2, 1, 4 and 3. The other faces
!   keep their order.
! - Test 2: edge 2 reversed as well.
! - Test 3: orders (1, 3, 2). Only the faces 3 and 4 have interior nodes,
!   21-22 and 23-24. Face 3 has direction 2 reversed, which swaps 21 and
!   22. Face 4 is transposed. Its two nodes lie in one row, so they keep
!   their order.
! - Test 4: order 2 has one node per face; nothing changes.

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
INTEGER(I4B) :: nptrs(64), want(64), edgeOrient(12), faceOrient(3, 6), ii

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(elemType=TypeElemNameOpt%Hexahedron, nsd=3_I4B, &
                  baseContinuity="H1", baseInterpolation="Lagrange", &
                  order=3_I4B, ipType=TypeInterpolationOpt%Equidistance, &
                  quadratureIsHomogeneous=.TRUE., quadratureIsOrder=.TRUE., &
                  quadratureOrder=[6_I4B])

! Test 1: faces 1, 2 and 6 reordered, edges unchanged
faceOrient = 1
faceOrient(:, 1) = [1, 1, -1]
faceOrient(:, 2) = [-1, 1, -1]
faceOrient(:, 6) = [-1, 1, 1]
CALL obj%SetFaceOrientation(faceOrient=faceOrient, tFace=6_I4B)
nptrs = [(ii, ii=1, 64)]
want = nptrs
want(33:36) = [33, 36, 35, 34]
want(37:40) = [40, 37, 38, 39]
want(53:56) = [54, 53, 56, 55]
CALL obj%Hexahedron_FixOrientOfNptrs(nptrs=nptrs, tsize=64_I4B)
CALL OK(ALL(nptrs .EQ. want), "faces 1, 2 and 6 reordered")

! Test 2: edge 2 reversed as well
edgeOrient = 1
edgeOrient(2) = -1
CALL obj%SetEdgeOrientation(edgeOrient=edgeOrient, tEdge=12_I4B)
nptrs = [(ii, ii=1, 64)]
want(11:12) = [12, 11]
CALL obj%Hexahedron_FixOrientOfNptrs(nptrs=nptrs, tsize=64_I4B)
CALL OK(ALL(nptrs .EQ. want), "edge 2 and faces 1, 2 and 6 reordered")

! Test 3: orders 1, 3 and 2
CALL obj%SetAnisotropicOrder(anisoOrder=[1_I4B, 3_I4B, 2_I4B])
edgeOrient = 1
CALL obj%SetEdgeOrientation(edgeOrient=edgeOrient, tEdge=12_I4B)
faceOrient = 1
faceOrient(:, 3) = [1, -1, 1]
faceOrient(:, 4) = [1, 1, -1]
CALL obj%SetFaceOrientation(faceOrient=faceOrient, tFace=6_I4B)
nptrs = [(ii, ii=1, 64)]
want = nptrs
want(21:22) = [22, 21]
CALL obj%Hexahedron_FixOrientOfNptrs(nptrs=nptrs, tsize=24_I4B)
CALL OK(ALL(nptrs .EQ. want), "orders 1, 3, 2: only face 3 changes")

! Test 4: order 2 has one node per face, nothing changes
CALL obj%SetIsotropicOrder(order=2_I4B)
nptrs = [(ii, ii=1, 64)]
CALL obj%Hexahedron_FixOrientOfNptrs(nptrs=nptrs, tsize=27_I4B)
CALL OK(ALL(nptrs .EQ. [(ii, ii=1, 64)]), "order 2: unchanged")

CALL obj%DEALLOCATE()
END PROGRAM main
