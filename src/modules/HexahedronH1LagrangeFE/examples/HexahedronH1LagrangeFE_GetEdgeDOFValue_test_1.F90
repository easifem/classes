!> author: Vikas Sharma, Ph. D.
! date: 2026-12-19
! summary: GetEdgeDOFValue on the twelve edges of a hexahedron
!
! The cell is a skewed hexahedron; its edges are straight. The function
! is f = (1 + x + 2y - z)**d. If d is at most the order of an edge, the
! projection on the edge is exact, so the DOFs inside the edge equal f
! at the equidistant nodes of the edge. For orders p = 1 to 4, with
! d = p, the test checks:
!
! - Test 1: without orientation, the nodes run from the first to the
!   second vertex of the edge.
! - Test 2: edges 1 and 12 are reversed, so their nodes run backwards.
! - Test 3: the unit constant gives ones.
!
! Test 4 sets the orders 2, 3 and 4 in x, y and z, reverses edges 2
! (along y) and 7 (along z) and uses d = 2. Each edge has the order of
! its direction.
!
! Each test also checks the number of DOFs, so order 1 checks that an
! edge has no DOF inside.

PROGRAM main
USE BaseType, ONLY: InterfaceScalarSubroutine
USE BaseType, ONLY: TypeElemNameOpt
USE BaseType, ONLY: TypeInterpolationOpt
USE BaseType, ONLY: fevaropt => TypeFEVariableOpt
USE BaseType, ONLY: math => TypeMathOpt
USE Display_Method, ONLY: ToString
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE HexahedronH1LagrangeFE_Class, ONLY: FE_ => HexahedronH1LagrangeFE_
USE HexahedronInterpolationUtility, ONLY: EdgeConnectivity_Hexahedron
USE Test_Method, ONLY: OK
USE UserFunction_Class, ONLY: UserFunction_
IMPLICIT NONE
REAL(DFP), PARAMETER :: tol = 1.0E-9_DFP
REAL(DFP), PARAMETER :: c(3) = [1.0_DFP, 2.0_DFP, -1.0_DFP]
INTEGER(I4B), PARAMETER :: edgeAxis(12) = [1, 2, 3, 2, 3, 1, 3, 3, 1, 2, &
                                           2, 1]
TYPE(FE_) :: obj
TYPE(UserFunction_) :: func
PROCEDURE(InterfaceScalarSubroutine), POINTER :: funcptr
REAL(DFP) :: xij(3, 8), massMat(20, 20), funcValue(100), ans(20)
INTEGER(I4B) :: ipiv(20), edgeCon(2, 12), p, deg, ord(3), &
                faceOrient(3, 6), edgeOrient(12)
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
edgeCon = EdgeConnectivity_Hexahedron(baseInterpol="LAGRANGE", &
                                      baseContinuity="H1")
faceOrient = 1

funcptr => F
CALL func%Initiate(name="f", returnType=fevaropt%scalar, &
                   argType=fevaropt%space, numArgs=4_I4B, numReturns=1_I4B)
CALL func%SetScalarFunctionPointer(funcptr)

DO p = 1, 4
  msg = "order "//ToString(p)//": "
  ord = p
  deg = p
  CALL obj%Initiate(elemType=TypeElemNameOpt%Hexahedron, nsd=3_I4B, &
                    baseContinuity="H1", baseInterpolation="Lagrange", &
                    order=p, ipType=TypeInterpolationOpt%Equidistance, &
                    quadratureIsHomogeneous=.TRUE., &
                    quadratureIsOrder=.TRUE., quadratureOrder=[2 * p])

  ! Test 1: no orientation
  CALL OK(AllEdges(reversed=SPREAD(.FALSE., 1, 12)), msg//"no orientation")

  ! Test 2: edges 1 and 12 reversed
  edgeOrient = 1
  edgeOrient([1, 12]) = -1
  CALL SetEdgeOrient()
  CALL OK(AllEdges(reversed=edgeOrient .EQ. -1), &
          msg//"edges 1 and 12 reversed")

  ! Test 3: the unit constant
  CALL OK(UnitConstant(), msg//"unit constant gives ones")

  IF (p .LT. 4) CALL obj%DEALLOCATE()
END DO

! Test 4: orders 2, 3 and 4, edges 2 and 7 reversed
ord = [2, 3, 4]
deg = 2
CALL obj%SetOrder(anisoOrder=ord)
edgeOrient = 1
edgeOrient([2, 7]) = -1
CALL SetEdgeOrient()
CALL OK(AllEdges(reversed=edgeOrient .EQ. -1), &
        "orders 2, 3, 4: edges 2 and 7 reversed")
CALL OK(UnitConstant(), "orders 2, 3, 4: unit constant gives ones")

CALL obj%DEALLOCATE()
CALL func%DEALLOCATE()
IF (ALLOCATED(msg)) DEALLOCATE (msg)

CONTAINS

SUBROUTINE SetEdgeOrient()
  CALL obj%SetOrientation(cellOrient=[1, 1, 1], faceOrient=faceOrient, &
                          edgeOrient=edgeOrient, tCell=3_I4B, tFace=6_I4B, &
                          tEdge=12_I4B, errCheck=.TRUE.)
END SUBROUTINE SetEdgeOrient

! Checks the DOFs of all edges against f at the equidistant nodes
FUNCTION AllEdges(reversed) RESULT(res)
  LOGICAL, INTENT(IN) :: reversed(12)
  LOGICAL :: res
  INTEGER(I4B) :: iedge, k, tsize, kk, q
  REAL(DFP) :: xa(3), xb(3), want, t

  res = .TRUE.
  DO iedge = 1, 12
    q = ord(edgeAxis(iedge))
    CALL obj%GetEdgeDOFValue( &
      xij=xij, times=0.0_DFP, localEdgeNumber=iedge, func=func, ans=ans, &
      tsize=tsize, massMat=massMat, ipiv=ipiv, funcValue=funcValue)
    res = res .AND. (tsize .EQ. MAX(q - 1, 0))
    xa = xij(:, edgeCon(1, iedge))
    xb = xij(:, edgeCon(2, iedge))
    DO k = 1, tsize
      kk = k
      IF (reversed(iedge)) kk = tsize + 1 - k
      t = REAL(kk, DFP) / REAL(q, DFP)
      want = Fx(xa + t * (xb - xa))
      res = res .AND. ABS(ans(k) - want) .LT. tol
    END DO
  END DO
END FUNCTION AllEdges

FUNCTION UnitConstant() RESULT(res)
  LOGICAL :: res
  INTEGER(I4B) :: iedge, tsize
  res = .TRUE.
  DO iedge = 1, 12
    CALL obj%GetEdgeDOFValue( &
      xij=xij, localEdgeNumber=iedge, ans=ans, tsize=tsize, &
      massMat=massMat, ipiv=ipiv, funcValue=funcValue)
    res = res .AND. (tsize .EQ. MAX(ord(edgeAxis(iedge)) - 1, 0))
    res = res .AND. ALL(ABS(ans(1:tsize) - 1.0_DFP) .LT. tol)
  END DO
END FUNCTION UnitConstant

FUNCTION Fx(x) RESULT(res)
  REAL(DFP), INTENT(IN) :: x(3)
  REAL(DFP) :: res
  res = (1.0_DFP + DOT_PRODUCT(c, x))**deg
END FUNCTION Fx

SUBROUTINE F(args, nargs, ans)
  REAL(DFP), INTENT(IN) :: args(:)
  INTEGER(I4B), INTENT(IN) :: nargs
  REAL(DFP), INTENT(INOUT) :: ans
  ans = Fx(args(1:3))
END SUBROUTINE F

END PROGRAM main
