!> author: Vikas Sharma, Ph. D.
! date: 2026-12-19
! summary: Line shapes on the six edges of a hierarchical tetrahedron
!
! The six edges have the orders 1 to 5, and three of them are reversed.
! The quadrature order is 6. The cell has the vertices (0,0,0), (2,0,0),
! (0,1,0) and (0,0,3). For each edge the test checks:
!
! - Test 1: the number of functions is the order of the edge plus one,
!   and the quadrature rule is the line rule of order 6.
! - Test 2: the weights times the Jacobian add up to the length.
! - Test 3: the functions and their derivatives along the edge are those
!   of the cell functions at the same points of the biunit tetrahedron.
!   The cell functions come from TetrahedronH1HieFE_GetLocalElemShapeData.
! - Test 4: the physical points lie on the edge.

PROGRAM main
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: TypeElemNameOpt
USE BaseType, ONLY: TypeInterpolationOpt
USE BasisOpt_Class, ONLY: BasisOpt_
USE Display_Method, ONLY: ToString
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE LineInterpolationUtility, ONLY: QuadratureNumber_Line
USE QuadraturePoint_Method, ONLY: Initiate
USE Test_Method, ONLY: OK
USE TetrahedronH1HierarchicalFE_Class, ONLY: &
  FE_ => TetrahedronH1HierarchicalFE_
USE TetrahedronInterpolationUtility, ONLY: EdgeConnectivity_Tetrahedron
IMPLICIT NONE
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), PARAMETER :: box(3) = [2.0_DFP, 1.0_DFP, 3.0_DFP]
! Corners of the biunit reference tetrahedron
REAL(DFP), PARAMETER :: corner(3, 4) = RESHAPE([ &
                        -1, -1, -1, 1, -1, -1, -1, 1, -1, -1, -1, 1], &
                        [3, 4])
INTEGER(I4B), PARAMETER :: gl = TypeInterpolationOpt%GaussLegendre
INTEGER(I4B), PARAMETER :: edgeOrder(6) = [1, 5, 3, 4, 2, 5]
INTEGER(I4B), PARAMETER :: edgeOrient(6) = [1, -1, -1, 1, 1, -1]
TYPE(FE_), TARGET :: fe
TYPE(BasisOpt_), POINTER :: obj
TYPE(ElemShapeData_) :: elemsd, cell
TYPE(QuadraturePoint_) :: quad, cellQuad
REAL(DFP) :: xe(3, 2), want(3), xi(3, 2), dir(3), s
REAL(DFP), ALLOCATABLE :: points(:, :)
INTEGER(I4B) :: iedge, ip, n, nips, offset, edgeCon(2, 6), &
                faceOrder(3, 4), faceOrient(3, 4)
LOGICAL :: isok
CHARACTER(:), ALLOCATABLE :: msg

CALL e%SetQuietMode(math%yes)

CALL fe%Initiate(elemType=TypeElemNameOpt%Tetrahedron, nsd=3_I4B, &
                 baseContinuity="H1", baseInterpolation="Hierarchical", &
                 order=5_I4B, quadratureIsHomogeneous=.TRUE., &
                 quadratureIsOrder=.TRUE., quadratureOrder=[6_I4B], &
                 quadratureType=[gl])
faceOrder = 5
faceOrient = 1
CALL fe%SetOrder(cellOrder=[5_I4B], faceOrder=faceOrder, &
                 edgeOrder=edgeOrder, tCell=1_I4B, tFace=4_I4B, &
                 tEdge=6_I4B, errCheck=.TRUE.)
CALL fe%SetOrientation(cellOrient=[1, 1, 1], faceOrient=faceOrient, &
                       edgeOrient=edgeOrient, tCell=3_I4B, tFace=4_I4B, &
                       tEdge=6_I4B, errCheck=.TRUE.)
obj => fe%opt

edgeCon = EdgeConnectivity_Tetrahedron(baseInterpol="HIERARCHY", &
                                       baseContinuity="H1")

! The edge functions come after the four vertex functions
offset = 4
DO iedge = 1, 6
  msg = "edge "//ToString(iedge)//": "
  n = edgeOrder(iedge) + 1
  xi = corner(:, edgeCon(:, iedge))
  ! Derivative of the reference coordinates along the biunit line
  dir = 0.5_DFP * (xi(:, 2) - xi(:, 1))
  DO ip = 1, 2
    xe(:, ip) = 0.5_DFP * (1.0_DFP + xi(:, ip)) * box
  END DO

  CALL obj%TetrahedronH1HieFE_GetEdgeElemShapeData( &
    elemsd=elemsd, quad=quad, xij=xe, localEdgeNumber=iedge)
  nips = elemsd%nips

  ! Test 1: functions and quadrature rule
  isok = elemsd%nns .EQ. n
  isok = isok .AND. nips .EQ. QuadratureNumber_Line(order=6_I4B, &
                                                    quadType=gl)
  CALL OK(isok, msg//"number of functions and of points")

  ! Test 2: length
  isok = ABS(SUM(elemsd%ws(1:nips) * elemsd%js(1:nips)) &
             - NORM2(xe(:, 2) - xe(:, 1))) .LT. tol
  CALL OK(isok, msg//"weights add up to the length")

  ! Test 3: the cell functions at the same points
  ALLOCATE (points(4, nips))
  points = 1.0_DFP
  DO ip = 1, nips
    s = 1.0_DFP + quad%points(1, ip)
    points(1:3, ip) = xi(:, 1) + s * dir
  END DO
  CALL Initiate(cellQuad, points=points)
  CALL obj%TetrahedronH1HieFE_GetLocalElemShapeData(elemsd=cell, &
                                                   quad=cellQuad)
  isok = ALL(ABS(elemsd%N(1:2, 1:nips) &
                 - cell%N(edgeCon(:, iedge), 1:nips)) .LT. tol)
  isok = isok .AND. ALL(ABS(elemsd%N(3:n, 1:nips) &
                            - cell%N(offset + 1:offset + n - 2, 1:nips)) &
                        .LT. tol)
  CALL OK(isok, msg//"traces of the cell functions")
  isok = .TRUE.
  DO ip = 1, nips
    isok = isok .AND. ALL(ABS( &
           elemsd%dNdXi(1:2, 1, ip) &
           - MATMUL(cell%dNdXi(edgeCon(:, iedge), 1:3, ip), dir)) .LT. tol)
    isok = isok .AND. ALL(ABS( &
           elemsd%dNdXi(3:n, 1, ip) &
           - MATMUL(cell%dNdXi(offset + 1:offset + n - 2, 1:3, ip), dir)) &
                          .LT. tol)
  END DO
  CALL OK(isok, msg//"derivatives of the cell functions")

  ! Test 4: physical points
  isok = .TRUE.
  DO ip = 1, nips
    want = 0.5_DFP * (1.0_DFP + points(1:3, ip)) * box
    isok = isok .AND. ALL(ABS(elemsd%coord(1:3, ip) - want) .LT. tol)
  END DO
  CALL OK(isok, msg//"physical points")

  DEALLOCATE (points)
  offset = offset + n - 2
END DO

obj => NULL()
CALL fe%DEALLOCATE()

END PROGRAM main
