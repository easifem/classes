!> author: Vikas Sharma, Ph. D.
! date: 2026-12-19
! summary: Line shapes on the twelve edges of a hierarchical hexahedron
!
! The twelve edges have the orders 1 to 4, and five of them are
! reversed. The quadrature orders are 2, 6 and 4 in x, y and z. The cell
! is the box [0, 2] x [0, 1] x [0, 3]. For each edge the test checks:
!
! - Test 1: the number of functions is the order of the edge plus one,
!   and the quadrature rule is the one of the edge direction.
! - Test 2: the weights times the Jacobian add up to the length.
! - Test 3: the functions and their derivatives along the edge are those
!   of the cell functions at the same points of the biunit hexahedron.
!   The cell functions come from HexahedronH1HieFE_GetLocalElemShapeData.
! - Test 4: the physical points lie on the edge of the box.

PROGRAM main
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: TypeElemNameOpt
USE BaseType, ONLY: TypeInterpolationOpt
USE BaseType, ONLY: math => TypeMathOpt
USE BasisOpt_Class, ONLY: BasisOpt_
USE Display_Method, ONLY: ToString
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE HexahedronH1HierarchicalFE_Class, ONLY: FE_ => HexahedronH1HierarchicalFE_
USE HexahedronInterpolationUtility, ONLY: EdgeConnectivity_Hexahedron
USE LineInterpolationUtility, ONLY: QuadratureNumber_Line
USE QuadraturePoint_Method, ONLY: Initiate
USE Test_Method, ONLY: OK
IMPLICIT NONE
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), PARAMETER :: box(3) = [2.0_DFP, 1.0_DFP, 3.0_DFP]
REAL(DFP), PARAMETER :: corner(3, 8) = RESHAPE([ &
                        -1, -1, -1, 1, -1, -1, 1, 1, -1, -1, 1, -1, &
                        -1, -1, 1, 1, -1, 1, 1, 1, 1, -1, 1, 1], [3, 8])
INTEGER(I4B), PARAMETER :: gl = TypeInterpolationOpt%GaussLegendre
INTEGER(I4B), PARAMETER :: edgeAxis(12) = [1, 2, 3, 2, 3, 1, 3, 3, 1, 2, &
                                           2, 1]
INTEGER(I4B), PARAMETER :: edgeOrder(12) = [1, 2, 3, 4, 2, 3, 4, 1, 4, 3, &
                                            2, 3]
INTEGER(I4B), PARAMETER :: edgeOrient(12) = [1, -1, -1, 1, 1, 1, -1, 1, &
                                             -1, 1, 1, -1]
INTEGER(I4B), PARAMETER :: qorder(3) = [2, 6, 4]
TYPE(FE_), TARGET :: fe
TYPE(BasisOpt_), POINTER :: obj
TYPE(ElemShapeData_) :: elemsd, cell
TYPE(QuadraturePoint_) :: quad, cellQuad
REAL(DFP) :: xe(3, 2), want(3), dir
REAL(DFP), ALLOCATABLE :: points(:, :)
INTEGER(I4B) :: iedge, ip, ax, n, nips, offset, edgeCon(2, 12), &
                faceOrder(3, 6), faceOrient(3, 6)
LOGICAL :: isok
CHARACTER(:), ALLOCATABLE :: msg

CALL e%SetQuietMode(math%yes)

CALL fe%Initiate(elemType=TypeElemNameOpt%Hexahedron, nsd=3_I4B, &
                 baseContinuity="H1", baseInterpolation="Hierarchical", &
                 order=4_I4B, quadratureIsHomogeneous=.TRUE., &
                 quadratureIsOrder=.TRUE., quadratureOrder=[2_I4B])
faceOrder = 4
faceOrient = 1
CALL fe%SetOrder(cellOrder=[4_I4B], faceOrder=faceOrder, &
                 edgeOrder=edgeOrder, tCell=1_I4B, tFace=6_I4B, &
                 tEdge=12_I4B, errCheck=.TRUE.)
CALL fe%SetOrientation(cellOrient=[1, 1, 1], faceOrient=faceOrient, &
                       edgeOrient=edgeOrient, tCell=3_I4B, tFace=6_I4B, &
                       tEdge=12_I4B, errCheck=.TRUE.)
obj => fe%opt
CALL obj%Hexahedron_SetQuadratureOrder(order=qorder)
CALL obj%Hexahedron_SetQuadratureType(quadratureType=[gl])

edgeCon = EdgeConnectivity_Hexahedron(baseInterpol="HIERARCHY", &
                                      baseContinuity="H1")

! The edge functions come after the eight vertex functions
offset = 8
DO iedge = 1, 12
  msg = "edge "//ToString(iedge)//": "
  ax = edgeAxis(iedge)
  n = edgeOrder(iedge) + 1
  ! Edges 6 (3-4) and 12 (7-8) run against x
  dir = corner(ax, edgeCon(2, iedge))
  DO ip = 1, 2
    xe(:, ip) = 0.5_DFP * (1.0_DFP + corner(:, edgeCon(ip, iedge))) * box
  END DO

  CALL obj%HexahedronH1HieFE_GetEdgeElemShapeData( &
    elemsd=elemsd, quad=quad, xij=xe, localEdgeNumber=iedge)
  nips = elemsd%nips

  ! Test 1: functions and quadrature rule
  isok = elemsd%nns .EQ. n
  isok = isok .AND. nips .EQ. QuadratureNumber_Line(order=qorder(ax), &
                                                    quadType=gl)
  CALL OK(isok, msg//"number of functions and of points")

  ! Test 2: length
  isok = ABS(SUM(elemsd%ws(1:nips) * elemsd%js(1:nips)) - box(ax)) .LT. tol
  CALL OK(isok, msg//"weights add up to the length")

  ! Test 3: the cell functions at the same points
  ALLOCATE (points(4, nips))
  points = 1.0_DFP
  DO ip = 1, nips
    points(1:3, ip) = corner(:, edgeCon(1, iedge))
    points(ax, ip) = dir * quad%points(1, ip)
  END DO
  CALL Initiate(cellQuad, points=points)
  CALL obj%HexahedronH1HieFE_GetLocalElemShapeData(elemsd=cell, &
                                                   quad=cellQuad)
  isok = ALL(ABS(elemsd%N(1:2, 1:nips) &
                 - cell%N(edgeCon(:, iedge), 1:nips)) .LT. tol)
  isok = isok .AND. ALL(ABS(elemsd%N(3:n, 1:nips) &
                            - cell%N(offset + 1:offset + n - 2, 1:nips)) &
                        .LT. tol)
  CALL OK(isok, msg//"traces of the cell functions")
  isok = ALL(ABS(elemsd%dNdXi(1:2, 1, 1:nips) &
                 - dir * cell%dNdXi(edgeCon(:, iedge), ax, 1:nips)) &
             .LT. tol)
  isok = isok .AND. ALL(ABS(elemsd%dNdXi(3:n, 1, 1:nips) &
                            - dir * cell%dNdXi(offset + 1:offset + n - 2, &
                                               ax, 1:nips)) .LT. tol)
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
