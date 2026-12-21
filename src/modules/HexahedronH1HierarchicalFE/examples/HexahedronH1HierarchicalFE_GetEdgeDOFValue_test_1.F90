!> author: Vikas Sharma, Ph. D.
! date: 2026-12-19
! summary: GetEdgeDOFValue on the twelve edges of a hierarchical hexahedron
!
! The cell is a skewed hexahedron; its edges are straight. The function
! is f = ((1 + x + 2y - z) / 4)**d. If d is at most the order of an edge,
! the projection on the edge is exact. Then the vertex functions times
! the vertex values, plus the edge functions times the DOFs inside the
! edge, give f at every point of the edge. The test takes these functions
! from the shape data of the cell.
!
! - Test 1: orders p = 1 to 4, with d = p and no reversed edge.
! - Test 2: the same orders, with edges 1, 3, 7 and 10 reversed.
! - Test 3: the edges have the orders 2 to 4, five edges are reversed,
!   and d = 2.
! - Test 4: the DOFs of the unit constant are zero.
!
! Each test also checks the number of DOFs, so order 1 checks that an
! edge has no DOF inside.

PROGRAM main
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: InterfaceScalarSubroutine
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: TypeElemNameOpt
USE BaseType, ONLY: fevaropt => TypeFEVariableOpt
USE BaseType, ONLY: math => TypeMathOpt
USE Display_Method, ONLY: ToString
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE HexahedronH1HierarchicalFE_Class, ONLY: FE_ => HexahedronH1HierarchicalFE_
USE HexahedronInterpolationUtility, ONLY: EdgeConnectivity_Hexahedron
USE QuadraturePoint_Method, ONLY: Initiate
USE Test_Method, ONLY: OK
USE UserFunction_Class, ONLY: UserFunction_
IMPLICIT NONE
REAL(DFP), PARAMETER :: tol = 1.0E-9_DFP
REAL(DFP), PARAMETER :: c(3) = [0.25_DFP, 0.5_DFP, -0.25_DFP]
REAL(DFP), PARAMETER :: corner(3, 8) = RESHAPE([ &
                        -1, -1, -1, 1, -1, -1, 1, 1, -1, -1, 1, -1, &
                        -1, -1, 1, 1, -1, 1, 1, 1, 1, -1, 1, 1], [3, 8])
! Points of an edge, from its first vertex (0) to the second (1)
INTEGER(I4B), PARAMETER :: np = 5
REAL(DFP), PARAMETER :: s(np) = [0.0_DFP, 0.13_DFP, 0.42_DFP, 0.77_DFP, &
                                 1.0_DFP]
TYPE(FE_) :: obj
TYPE(UserFunction_) :: func
PROCEDURE(InterfaceScalarSubroutine), POINTER :: funcptr
REAL(DFP) :: xij(3, 8), massMat(20, 20), funcValue(100), ans(20)
INTEGER(I4B) :: ipiv(20), edgeCon(2, 12), p, deg, edgeOrder(12), &
                faceOrder(3, 6), faceOrient(3, 6), edgeOrient(12)
CHARACTER(:), ALLOCATABLE :: msg

CALL e%SetQuietMode(math%yes)

xij(:, 1) = [0.1_DFP, 0.0_DFP, 0.0_DFP]
xij(:, 2) = [2.0_DFP, 0.2_DFP, 0.0_DFP]
xij(:, 3) = [2.2_DFP, 1.1_DFP, 0.1_DFP]
xij(:, 4) = [0.0_DFP, 1.0_DFP, 0.3_DFP]
xij(:, 5) = [0.2_DFP, 0.1_DFP, 3.0_DFP]
xij(:, 6) = [2.1_DFP, 0.0_DFP, 2.9_DFP]
xij(:, 7) = [2.3_DFP, 1.2_DFP, 3.2_DFP]
xij(:, 8) = [0.1_DFP, 1.0_DFP, 3.1_DFP]
edgeCon = EdgeConnectivity_Hexahedron(baseInterpol="HIERARCHY", &
                                      baseContinuity="H1")
faceOrient = 1

funcptr => F
CALL func%Initiate(name="f", returnType=fevaropt%scalar, &
                   argType=fevaropt%space, numArgs=4_I4B, numReturns=1_I4B)
CALL func%SetScalarFunctionPointer(funcptr)

DO p = 1, 4
  msg = "order "//ToString(p)//": "
  edgeOrder = p
  deg = p
  CALL obj%Initiate(elemType=TypeElemNameOpt%Hexahedron, nsd=3_I4B, &
                    baseContinuity="H1", baseInterpolation="Hierarchical", &
                    order=p, quadratureIsHomogeneous=.TRUE., &
                    quadratureIsOrder=.TRUE., quadratureOrder=[8_I4B])
  CALL obj%SetOrder(order=p)

  ! Test 1: no reversed edge
  edgeOrient = 1
  CALL SetEdgeOrient()
  CALL OK(AllEdges(), msg//"no reversed edge")

  ! Test 2: reversed edges
  edgeOrient([1, 3, 7, 10]) = -1
  CALL SetEdgeOrient()
  CALL OK(AllEdges(), msg//"edges 1, 3, 7 and 10 reversed")

  ! Test 4: the unit constant
  CALL OK(UnitConstant(), msg//"unit constant gives zeros")

  IF (p .LT. 4) CALL obj%DEALLOCATE()
END DO

! Test 3: each edge has its own order
edgeOrder = [2, 3, 4, 4, 3, 2, 3, 4, 2, 3, 2, 4]
edgeOrient = [-1, 1, 1, -1, 1, 1, -1, 1, 1, -1, 1, -1]
faceOrder = 4
deg = 2
CALL obj%SetOrder(cellOrder=[4_I4B], faceOrder=faceOrder, &
                  edgeOrder=edgeOrder, tCell=1_I4B, tFace=6_I4B, &
                  tEdge=12_I4B, errCheck=.TRUE.)
CALL SetEdgeOrient()
CALL OK(AllEdges(), "orders 2 to 4: five edges reversed")
CALL OK(UnitConstant(), "orders 2 to 4: unit constant gives zeros")

CALL obj%DEALLOCATE()
CALL func%DEALLOCATE()

CONTAINS

SUBROUTINE SetEdgeOrient()
  CALL obj%SetOrientation(cellOrient=[1, 1, 1], faceOrient=faceOrient, &
                          edgeOrient=edgeOrient, tCell=3_I4B, tFace=6_I4B, &
                          tEdge=12_I4B, errCheck=.TRUE.)
END SUBROUTINE SetEdgeOrient

! The DOFs of each edge give f at the points of the edge
FUNCTION AllEdges() RESULT(res)
  LOGICAL :: res
  TYPE(ElemShapeData_) :: cell
  TYPE(QuadraturePoint_) :: quad
  REAL(DFP) :: points(4, np), xa(3), xb(3), uh
  INTEGER(I4B) :: iedge, ip, tsize, offset, v(2)

  res = .TRUE.
  ! The edge functions come after the eight vertex functions
  offset = 8
  DO iedge = 1, 12
    CALL obj%GetEdgeDOFValue( &
      xij=xij, times=0.0_DFP, localEdgeNumber=iedge, func=func, ans=ans, &
      tsize=tsize, massMat=massMat, ipiv=ipiv, funcValue=funcValue)
    res = res .AND. (tsize .EQ. edgeOrder(iedge) - 1)
    IF (.NOT. res) RETURN

    v = edgeCon(:, iedge)
    points = 1.0_DFP
    DO ip = 1, np
      points(1:3, ip) = (1.0_DFP - s(ip)) * corner(:, v(1)) &
                        + s(ip) * corner(:, v(2))
    END DO
    CALL Initiate(quad, points=points)
    CALL obj%GetLocalElemShapeData(elemsd=cell, quad=quad)

    xa = xij(:, v(1))
    xb = xij(:, v(2))
    DO ip = 1, np
      uh = cell%N(v(1), ip) * Fx(xa) + cell%N(v(2), ip) * Fx(xb) &
           + DOT_PRODUCT(cell%N(offset + 1:offset + tsize, ip), ans(1:tsize))
      res = res .AND. ABS(uh - Fx(xa + s(ip) * (xb - xa))) .LT. tol
    END DO
    offset = offset + tsize
  END DO
END FUNCTION AllEdges

FUNCTION UnitConstant() RESULT(res)
  LOGICAL :: res
  INTEGER(I4B) :: iedge, tsize
  res = .TRUE.
  DO iedge = 1, 12
    ans = 1.0_DFP
    CALL obj%GetEdgeDOFValue( &
      xij=xij, localEdgeNumber=iedge, ans=ans, tsize=tsize, &
      massMat=massMat, ipiv=ipiv, funcValue=funcValue)
    res = res .AND. (tsize .EQ. edgeOrder(iedge) - 1)
    res = res .AND. ALL(ABS(ans(1:tsize)) .LT. tol)
  END DO
END FUNCTION UnitConstant

FUNCTION Fx(x) RESULT(res)
  REAL(DFP), INTENT(IN) :: x(3)
  REAL(DFP) :: res
  res = (0.25_DFP + DOT_PRODUCT(c, x))**deg
END FUNCTION Fx

SUBROUTINE F(args, nargs, ans)
  REAL(DFP), INTENT(IN) :: args(:)
  INTEGER(I4B), INTENT(IN) :: nargs
  REAL(DFP), INTENT(INOUT) :: ans
  ans = Fx(args(1:3))
END SUBROUTINE F

END PROGRAM main
