!> author: Vikas Sharma, Ph. D.
! date: 2026-12-17
! summary: Line shapes on one edge of a cubic tetrahedron
!
! The edge runs from a = (1, 0, 0) to b = (3, 1, 2), so its length is 3.
! A cubic Lagrange line basis has its nodes at t = 0, 1, 1/3 and 2/3,
! where t is the distance from a divided by the length. The test checks:
!
! - Test 1: the points lie on the edge and the weights sum to the length.
! - Test 2: the functions interpolate g(t) = t**3 at the points.
! - Test 3: if edge 1 of the cell is reversed and `localEdgeNumber` is 1,
!   the two interior functions swap, so their nodes are at 2/3 and 1/3.
! - Test 4: without `localEdgeNumber`, the orientation is not used.

PROGRAM main
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: TypeElemNameOpt
USE BaseType, ONLY: TypeInterpolationOpt
USE BaseType, ONLY: math => TypeMathOpt
USE BasisOpt_Class, ONLY: BasisOpt_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), PARAMETER :: a(3) = [1.0_DFP, 0.0_DFP, 0.0_DFP]
REAL(DFP), PARAMETER :: b(3) = [3.0_DFP, 1.0_DFP, 2.0_DFP]
REAL(DFP), PARAMETER :: tnode(4) = [0.0_DFP, 1.0_DFP, &
                                    1.0_DFP / 3.0_DFP, 2.0_DFP / 3.0_DFP]
TYPE(BasisOpt_) :: obj
TYPE(ElemShapeData_) :: elemsd
TYPE(QuadraturePoint_) :: quad
REAL(DFP) :: xij(3, 2)
LOGICAL :: isok

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(elemType=TypeElemNameOpt%Tetrahedron, nsd=3_I4B, &
                  baseContinuity="H1", baseInterpolation="Lagrange", &
                  order=3_I4B, ipType=TypeInterpolationOpt%Equidistance, &
                  quadratureIsHomogeneous=.TRUE., quadratureIsOrder=.TRUE., &
                  quadratureOrder=[6_I4B])
xij(:, 1) = a
xij(:, 2) = b

! Test 1: points and weights
CALL obj%TetrahedronH1LagFE_GetEdgeElemShapeData(elemsd=elemsd, quad=quad, &
                                                 xij=xij)
CALL OK(elemsd%nns .EQ. 4, "four functions")
isok = ABS(SUM(elemsd%ws(1:elemsd%nips) * elemsd%js(1:elemsd%nips)) &
           - 3.0_DFP) .LT. tol
CALL OK(isok, "weights sum to the length")
CALL OK(OnEdge(), "points lie on the edge")

! Test 2: interpolation of t**3
CALL OK(Interpolates(tnode), "interpolates t**3")

! Test 3: edge 1 reversed
CALL obj%SetEdgeOrientation(edgeOrient=[-1, 1, 1, 1, 1, 1], tEdge=6_I4B)
CALL obj%TetrahedronH1LagFE_GetEdgeElemShapeData( &
  elemsd=elemsd, quad=quad, xij=xij, localEdgeNumber=1_I4B)
CALL OK(Interpolates(tnode([1, 2, 4, 3])), "edge 1 reversed: nodes swap")

! Test 4: edge 2 is not reversed, and no edge number means no orientation
CALL obj%TetrahedronH1LagFE_GetEdgeElemShapeData( &
  elemsd=elemsd, quad=quad, xij=xij, localEdgeNumber=2_I4B)
CALL OK(Interpolates(tnode), "edge 2 kept")
CALL obj%TetrahedronH1LagFE_GetEdgeElemShapeData( &
  elemsd=elemsd, quad=quad, xij=xij)
CALL OK(Interpolates(tnode), "no edge number: no orientation")

CALL obj%DEALLOCATE()

CONTAINS

! Distance of a point from a, divided by the length
FUNCTION Param(x) RESULT(t)
  REAL(DFP), INTENT(IN) :: x(3)
  REAL(DFP) :: t
  t = NORM2(x - a) / 3.0_DFP
END FUNCTION Param

FUNCTION OnEdge() RESULT(ans)
  LOGICAL :: ans
  INTEGER(I4B) :: ip
  REAL(DFP) :: t
  ans = .TRUE.
  DO ip = 1, elemsd%nips
    t = Param(elemsd%coord(:, ip))
    ans = ans .AND. &
          ALL(ABS(elemsd%coord(:, ip) - (a + t * (b - a))) .LT. tol)
  END DO
END FUNCTION OnEdge

FUNCTION Interpolates(nodes) RESULT(ans)
  REAL(DFP), INTENT(IN) :: nodes(4)
  LOGICAL :: ans
  INTEGER(I4B) :: ip
  REAL(DFP) :: t
  ans = .TRUE.
  DO ip = 1, elemsd%nips
    t = Param(elemsd%coord(:, ip))
    ans = ans .AND. &
          ABS(DOT_PRODUCT(nodes**3, elemsd%N(1:4, ip)) - t**3) .LT. tol
  END DO
END FUNCTION Interpolates

END PROGRAM main
