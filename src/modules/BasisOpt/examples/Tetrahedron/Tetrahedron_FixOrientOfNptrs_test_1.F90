!> author: Vikas Sharma, Ph. D.
! date: 2026-12-17
! summary: Tetrahedron_FixOrientOfNptrs reverses the reversed edges
!
! A cubic tetrahedron has 20 nodes: 4 vertices, two nodes on each of the
! six edges (5-16), one node on each face (17-20). Edges 2 and 6 are
! reversed. Their node pairs swap; every other node stays.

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
INTEGER(I4B) :: nptrs(20), want(20), ii

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(elemType=TypeElemNameOpt%Tetrahedron, nsd=3_I4B, &
                  baseContinuity="H1", baseInterpolation="Lagrange", &
                  order=3_I4B, ipType=TypeInterpolationOpt%Equidistance, &
                  quadratureIsHomogeneous=.TRUE., quadratureIsOrder=.TRUE., &
                  quadratureOrder=[6_I4B])

! Test 1: no edge orientation, nothing changes
nptrs = [(ii, ii=1, 20)]
CALL obj%Tetrahedron_FixOrientOfNptrs(nptrs=nptrs, tsize=20_I4B)
CALL OK(ALL(nptrs .EQ. [(ii, ii=1, 20)]), "no orientation: unchanged")

! Test 2: edges 2 and 6 reversed
CALL obj%SetEdgeOrientation(edgeOrient=[1, -1, 1, 1, 1, -1], tEdge=6_I4B)
nptrs = [(ii, ii=1, 20)]
want = nptrs
want(7:8) = [8, 7]
want(15:16) = [16, 15]
CALL obj%Tetrahedron_FixOrientOfNptrs(nptrs=nptrs, tsize=20_I4B)
CALL OK(ALL(nptrs .EQ. want), "edges 2 and 6 reversed")

! Test 3: order 2 has one node per edge, nothing changes
CALL obj%SetIsotropicOrder(order=2_I4B)
nptrs = [(ii, ii=1, 20)]
CALL obj%Tetrahedron_FixOrientOfNptrs(nptrs=nptrs, tsize=10_I4B)
CALL OK(ALL(nptrs .EQ. [(ii, ii=1, 20)]), "order 2: unchanged")

CALL obj%DEALLOCATE()
END PROGRAM main
