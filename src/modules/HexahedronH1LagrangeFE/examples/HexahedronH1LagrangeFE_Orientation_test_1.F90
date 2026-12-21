!> author: Vikas Sharma, Ph. D.
! date: 2026-12-18
! summary: SetOrientation and FixOrientOfNptrs of a cubic hexahedron
!
! SetOrientation stores the edge orientation. FixOrientOfNptrs then
! reverses the two nodes of each reversed edge. GetGlobalElemShapeData
! swaps the same two functions, so the functions follow the reordered
! node numbers. Edge k holds the nodes 8 + 2k - 1 and 8 + 2k.

PROGRAM main
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: TypeElemNameOpt
USE BaseType, ONLY: TypeInterpolationOpt
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE HexahedronH1LagrangeFE_Class, ONLY: FE_ => HexahedronH1LagrangeFE_
USE Test_Method, ONLY: OK
IMPLICIT NONE
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
TYPE(FE_) :: obj, geo
TYPE(ElemShapeData_) :: plain, flipped, geoShapes
TYPE(QuadraturePoint_) :: quad
INTEGER(I4B) :: nptrs(64), want(64), ii, n
INTEGER(I4B) :: faceOrient(3, 6), edgeOrient(12)
REAL(DFP) :: xij(3, 8)

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(elemType=TypeElemNameOpt%Hexahedron, nsd=3_I4B, &
                  baseContinuity="H1", baseInterpolation="Lagrange", &
                  order=3_I4B, ipType=TypeInterpolationOpt%Equidistance, &
                  quadratureIsHomogeneous=.TRUE., quadratureIsOrder=.TRUE., &
                  quadratureOrder=[6_I4B])
CALL geo%Initiate(elemType=TypeElemNameOpt%Hexahedron, nsd=3_I4B, &
                  baseContinuity="H1", baseInterpolation="Lagrange", &
                  order=1_I4B, ipType=TypeInterpolationOpt%Equidistance, &
                  quadratureIsHomogeneous=.TRUE., quadratureIsOrder=.TRUE., &
                  quadratureOrder=[6_I4B])

! The unit cube
xij(:, 1) = [0.0_DFP, 0.0_DFP, 0.0_DFP]
xij(:, 2) = [1.0_DFP, 0.0_DFP, 0.0_DFP]
xij(:, 3) = [1.0_DFP, 1.0_DFP, 0.0_DFP]
xij(:, 4) = [0.0_DFP, 1.0_DFP, 0.0_DFP]
xij(:, 5:8) = xij(:, 1:4)
xij(3, 5:8) = 1.0_DFP

CALL obj%GetQuadraturePoints(quad)
CALL geo%GetLocalElemShapeData(elemsd=geoShapes, quad=quad)
CALL obj%GetLocalElemShapeData(elemsd=plain, quad=quad)
CALL obj%GetGlobalElemShapeData(elemsd=plain, xij=xij, geoelemsd=geoShapes)

faceOrient = 1
edgeOrient = 1
edgeOrient(1) = -1
edgeOrient(12) = -1
CALL obj%SetOrientation(cellOrient=[1, 1, 1], faceOrient=faceOrient, &
                        edgeOrient=edgeOrient, tCell=3_I4B, tFace=6_I4B, &
                        tEdge=12_I4B, errCheck=.TRUE.)

! Test 1: FixOrientOfNptrs reverses edges 1 and 12
nptrs = [(ii, ii=1, 64)]
want = nptrs
want(9:10) = [10, 9]
want(31:32) = [32, 31]
CALL obj%FixOrientOfNptrs(nptrs=nptrs, tsize=64_I4B)
CALL OK(ALL(nptrs .EQ. want), "FixOrientOfNptrs: edges 1 and 12")

! Test 2: the global shape functions are swapped in the same way
CALL obj%GetLocalElemShapeData(elemsd=flipped, quad=quad)
CALL obj%GetGlobalElemShapeData(elemsd=flipped, xij=xij, &
                                geoelemsd=geoShapes)
n = plain%nips
CALL OK(ALL(ABS(flipped%N(1:64, 1:n) - plain%N(want, 1:n)) .LT. tol), &
        "GetGlobalElemShapeData: same order as FixOrientOfNptrs")

CALL obj%DEALLOCATE()
CALL geo%DEALLOCATE()
END PROGRAM main
