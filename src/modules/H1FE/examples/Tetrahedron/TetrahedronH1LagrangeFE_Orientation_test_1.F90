!> author: Vikas Sharma, Ph. D.
! date: 2026-12-17
! summary: SetOrientation and FixOrientOfNptrs of a cubic tetrahedron
!
! SetOrientation stores the edge orientation. FixOrientOfNptrs then
! reverses the two nodes of each reversed edge. GetGlobalElemShapeData
! swaps the same two functions, so the functions follow the reordered
! node numbers.

PROGRAM main
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: TypeElemNameOpt
USE BaseType, ONLY: TypeInterpolationOpt
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE TetrahedronH1LagrangeFE_Class, ONLY: FE_ => TetrahedronH1LagrangeFE_
IMPLICIT NONE
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
TYPE(FE_) :: obj, geo
TYPE(ElemShapeData_) :: plain, flipped, geoShapes
TYPE(QuadraturePoint_) :: quad
INTEGER(I4B) :: nptrs(20), want(20), ii, n
INTEGER(I4B) :: faceOrient(3, 4), edgeOrient(6)
REAL(DFP) :: xij(3, 4)

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(elemType=TypeElemNameOpt%Tetrahedron, nsd=3_I4B, &
                  baseContinuity="H1", baseInterpolation="Lagrange", &
                  order=3_I4B, ipType=TypeInterpolationOpt%Equidistance, &
                  quadratureIsHomogeneous=.TRUE., quadratureIsOrder=.TRUE., &
                  quadratureOrder=[6_I4B])
CALL geo%Initiate(elemType=TypeElemNameOpt%Tetrahedron, nsd=3_I4B, &
                  baseContinuity="H1", baseInterpolation="Lagrange", &
                  order=1_I4B, ipType=TypeInterpolationOpt%Equidistance, &
                  quadratureIsHomogeneous=.TRUE., quadratureIsOrder=.TRUE., &
                  quadratureOrder=[6_I4B])

xij = 0.0_DFP
xij(1, 2) = 1.0_DFP
xij(2, 3) = 1.0_DFP
xij(3, 4) = 1.0_DFP

CALL obj%GetQuadraturePoints(quad)
CALL geo%GetLocalElemShapeData(elemsd=geoShapes, quad=quad)
CALL obj%GetLocalElemShapeData(elemsd=plain, quad=quad)
CALL obj%GetGlobalElemShapeData(elemsd=plain, xij=xij, geoelemsd=geoShapes)

faceOrient = 0
faceOrient(2, :) = 1
edgeOrient = [-1, 1, 1, 1, -1, 1]
CALL obj%SetOrientation(cellOrient=[1, 1, 1], faceOrient=faceOrient, &
                        edgeOrient=edgeOrient, tCell=3_I4B, tFace=4_I4B, &
                        tEdge=6_I4B, errCheck=.TRUE.)

! Test 1: FixOrientOfNptrs reverses edges 1 and 5
nptrs = [(ii, ii=1, 20)]
want = nptrs
want(5:6) = [6, 5]
want(13:14) = [14, 13]
CALL obj%FixOrientOfNptrs(nptrs=nptrs, tsize=20_I4B)
CALL OK(ALL(nptrs .EQ. want), "FixOrientOfNptrs: edges 1 and 5")

! Test 2: the global shape functions are swapped in the same way
CALL obj%GetLocalElemShapeData(elemsd=flipped, quad=quad)
CALL obj%GetGlobalElemShapeData(elemsd=flipped, xij=xij, &
                                geoelemsd=geoShapes)
n = plain%nips
CALL OK(ALL(ABS(flipped%N(1:20, 1:n) - plain%N(want, 1:n)) .LT. tol), &
        "GetGlobalElemShapeData: same order as FixOrientOfNptrs")

CALL obj%DEALLOCATE()
CALL geo%DEALLOCATE()
END PROGRAM main
