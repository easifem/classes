!> author: Vikas Sharma, Ph. D.
! date: 2026-12-19
! summary: Line shapes on one edge of a hexahedron with orders 1, 3, 2
!
! The cell has the orders 1, 3 and 2 in x, y and z, and the quadrature
! orders 2, 6 and 4. Every line is the edge from a = (1, 0, 0) to
! b = (3, 1, 2), of length 3. Let t be the distance from a divided by the
! length. The test checks:
!
! - Test 1: edge 2 (1-4) follows y. It has 4 functions and the Gauss
!   rule of order 6. The points lie on the edge and the weights sum to
!   the length.
! - Test 2: its nodes are at t = 0, 1, 1/3 and 2/3: the functions
!   interpolate g(t) = t**3.
! - Test 3: if edge 2 of the cell is reversed, its two interior
!   functions swap, so their nodes are at 2/3 and 1/3.
! - Test 4: edge 4 (2-3) is not reversed, and without
!   `localEdgeNumber` the orientation is not used.
! - Test 5: edge 3 (1-5) follows z. It has 3 functions and the rule of
!   order 4; its nodes are at t = 0, 1 and 1/2.
! - Test 6: without `localEdgeNumber` and `idir` the line follows x and
!   has 2 functions.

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
USE LineInterpolationUtility, ONLY: QuadratureNumber_Line
USE Test_Method, ONLY: OK
IMPLICIT NONE
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
INTEGER(I4B), PARAMETER :: gl = TypeInterpolationOpt%GaussLegendre
REAL(DFP), PARAMETER :: a(3) = [1.0_DFP, 0.0_DFP, 0.0_DFP]
REAL(DFP), PARAMETER :: b(3) = [3.0_DFP, 1.0_DFP, 2.0_DFP]
REAL(DFP), PARAMETER :: tnode(4) = [0.0_DFP, 1.0_DFP, &
                                    1.0_DFP / 3.0_DFP, 2.0_DFP / 3.0_DFP]
TYPE(BasisOpt_) :: obj
TYPE(ElemShapeData_) :: elemsd
TYPE(QuadraturePoint_) :: quad
REAL(DFP) :: xij(3, 2)
INTEGER(I4B) :: edgeOrient(12)
LOGICAL :: isok

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(elemType=TypeElemNameOpt%Hexahedron, nsd=3_I4B, &
                  baseContinuity="H1", baseInterpolation="Lagrange", &
                  anisoOrder=[1_I4B, 3_I4B, 2_I4B], &
                  ipType=TypeInterpolationOpt%Equidistance, &
                  quadratureIsHomogeneous=.TRUE., quadratureIsOrder=.TRUE., &
                  quadratureOrder=[2_I4B])
CALL obj%Hexahedron_SetQuadratureOrder(order=[2_I4B, 6_I4B, 4_I4B])
CALL obj%Hexahedron_SetQuadratureType(quadratureType=[gl])
xij(:, 1) = a
xij(:, 2) = b

! Test 1: points and weights on edge 2
CALL obj%HexahedronH1LagFE_GetEdgeElemShapeData( &
  elemsd=elemsd, quad=quad, xij=xij, localEdgeNumber=2_I4B)
CALL OK(elemsd%nns .EQ. 4, "edge 2: four functions")
CALL OK(elemsd%nips .EQ. QuadratureNumber_Line(order=6, quadType=gl), &
        "edge 2: Gauss rule of order 6")
isok = ABS(SUM(elemsd%ws(1:elemsd%nips) * elemsd%js(1:elemsd%nips)) &
           - 3.0_DFP) .LT. tol
CALL OK(isok, "edge 2: weights sum to the length")
CALL OK(OnEdge(), "edge 2: points lie on the edge")

! Test 2: interpolation of t**3
CALL OK(Interpolates(tnode, 3), "edge 2: interpolates t**3")

! Test 3: edge 2 reversed
edgeOrient = 1
edgeOrient(2) = -1
CALL obj%SetEdgeOrientation(edgeOrient=edgeOrient, tEdge=12_I4B)
CALL obj%HexahedronH1LagFE_GetEdgeElemShapeData( &
  elemsd=elemsd, quad=quad, xij=xij, localEdgeNumber=2_I4B)
CALL OK(Interpolates(tnode([1, 2, 4, 3]), 3), &
        "edge 2 reversed: nodes swap")

! Test 4: edge 4 is not reversed, and no edge number means no orientation
CALL obj%HexahedronH1LagFE_GetEdgeElemShapeData( &
  elemsd=elemsd, quad=quad, xij=xij, localEdgeNumber=4_I4B)
CALL OK(Interpolates(tnode, 3), "edge 4 kept")
CALL obj%HexahedronH1LagFE_GetEdgeElemShapeData( &
  elemsd=elemsd, quad=quad, xij=xij, idir=2_I4B)
CALL OK(Interpolates(tnode, 3), "no edge number: no orientation")

! Test 5: edge 3 follows z
CALL obj%HexahedronH1LagFE_GetEdgeElemShapeData( &
  elemsd=elemsd, quad=quad, xij=xij, localEdgeNumber=3_I4B)
CALL OK(elemsd%nns .EQ. 3, "edge 3: three functions")
CALL OK(elemsd%nips .EQ. QuadratureNumber_Line(order=4, quadType=gl), &
        "edge 3: Gauss rule of order 4")
CALL OK(Interpolates([0.0_DFP, 1.0_DFP, 0.5_DFP], 2), &
        "edge 3: interpolates t**2")

! Test 6: the default direction is x
CALL obj%HexahedronH1LagFE_GetEdgeElemShapeData( &
  elemsd=elemsd, quad=quad, xij=xij)
CALL OK(elemsd%nns .EQ. 2, "default direction: two functions")
CALL OK(Interpolates([0.0_DFP, 1.0_DFP], 1), &
        "default direction: interpolates t")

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

! The functions with nodes at `nodes` interpolate t**p
FUNCTION Interpolates(nodes, p) RESULT(ans)
  REAL(DFP), INTENT(IN) :: nodes(:)
  INTEGER(I4B), INTENT(IN) :: p
  LOGICAL :: ans
  INTEGER(I4B) :: ip, n
  REAL(DFP) :: t
  n = SIZE(nodes)
  ans = elemsd%nns .EQ. n
  IF (.NOT. ans) RETURN
  DO ip = 1, elemsd%nips
    t = Param(elemsd%coord(:, ip))
    ans = ans .AND. &
          ABS(DOT_PRODUCT(nodes**p, elemsd%N(1:n, ip)) - t**p) .LT. tol
  END DO
END FUNCTION Interpolates

END PROGRAM main
