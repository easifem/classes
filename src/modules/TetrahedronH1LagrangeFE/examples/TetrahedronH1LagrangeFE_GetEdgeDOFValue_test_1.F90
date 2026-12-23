!> author: Vikas Sharma, Ph. D.
! date: 2026-12-17
! summary: GetEdgeDOFValue on the six edges of a tetrahedron
!
! The cell is a skewed tetrahedron. The function is
! f = (1 + x + 2y - z)**p, a polynomial of the cell order p. The
! projection on an edge is then exact, so the DOFs inside the edge equal
! f at the equidistant nodes of the edge. For orders 1, 2 and 3 the test
! checks:
!
! - Test 1: without orientation, the nodes run from the first to the
!   second vertex of the edge.
! - Test 2: edges 1 and 5 are reversed, so their nodes run backwards.
! - Test 3: the unit constant gives ones.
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
USE Test_Method, ONLY: OK
USE TetrahedronH1LagrangeFE_Class, ONLY: FE_ => TetrahedronH1LagrangeFE_
USE TetrahedronInterpolationUtility, ONLY: EdgeConnectivity_Tetrahedron
USE UserFunction_Class, ONLY: UserFunction_
IMPLICIT NONE
REAL(DFP), PARAMETER :: tol = 1.0E-9_DFP
REAL(DFP), PARAMETER :: c(3) = [1.0_DFP, 2.0_DFP, -1.0_DFP]
INTEGER(I4B), PARAMETER :: edgeOrient(6) = [-1, 1, 1, 1, -1, 1]
TYPE(FE_) :: obj
TYPE(UserFunction_) :: func
PROCEDURE(InterfaceScalarSubroutine), POINTER :: funcptr
REAL(DFP) :: xij(3, 4), massMat(20, 20), funcValue(100), ans(20)
INTEGER(I4B) :: ipiv(20), edgeCon(2, 6), p, faceOrient(3, 4)
CHARACTER(:), ALLOCATABLE :: msg

CALL e%SetQuietMode(math%yes)

xij(:, 1) = [0.1_DFP, 0.0_DFP, 0.0_DFP]
xij(:, 2) = [2.0_DFP, 0.2_DFP, 0.0_DFP]
xij(:, 3) = [0.0_DFP, 1.0_DFP, 0.3_DFP]
xij(:, 4) = [0.2_DFP, 0.1_DFP, 3.0_DFP]
edgeCon = EdgeConnectivity_Tetrahedron(baseInterpol="LAGRANGE", &
                                       baseContinuity="H1")
faceOrient = 0
faceOrient(2, :) = 1

funcptr => F
CALL func%Initiate(name="f", returnType=fevaropt%scalar, &
                   argType=fevaropt%space, numArgs=4_I4B, numReturns=1_I4B)
CALL func%SetScalarFunctionPointer(funcptr)

DO p = 1, 3
  msg = "order "//ToString(p)//": "
  CALL obj%Initiate(elemType=TypeElemNameOpt%Tetrahedron, nsd=3_I4B, &
                    baseContinuity="H1", baseInterpolation="Lagrange", &
                    order=p, ipType=TypeInterpolationOpt%Equidistance, &
                    quadratureIsHomogeneous=.TRUE., &
                    quadratureIsOrder=.TRUE., quadratureOrder=[2 * p])

  ! Test 1: no orientation
  CALL OK(AllEdges(reversed=SPREAD(.FALSE., 1, 6)), msg//"no orientation")

  ! Test 2: edges 1 and 5 reversed
  CALL obj%SetOrientation(cellOrient=[1, 1, 1], faceOrient=faceOrient, &
                          edgeOrient=edgeOrient, tCell=3_I4B, tFace=4_I4B, &
                          tEdge=6_I4B, errCheck=.TRUE.)
  CALL OK(AllEdges(reversed=edgeOrient .EQ. -1), &
          msg//"edges 1 and 5 reversed")

  ! Test 3: the unit constant
  CALL OK(UnitConstant(), msg//"unit constant gives ones")

  CALL obj%DEALLOCATE()
END DO

CALL func%DEALLOCATE()
IF (ALLOCATED(msg)) DEALLOCATE (msg)

CONTAINS

! Checks the DOFs of all edges against f at the equidistant nodes
FUNCTION AllEdges(reversed) RESULT(res)
  LOGICAL, INTENT(IN) :: reversed(6)
  LOGICAL :: res
  INTEGER(I4B) :: iedge, k, tsize, kk
  REAL(DFP) :: xa(3), xb(3), want, t

  res = .TRUE.
  DO iedge = 1, 6
    CALL obj%GetEdgeDOFValue( &
      xij=xij, times=0.0_DFP, localEdgeNumber=iedge, func=func, ans=ans, &
      tsize=tsize, massMat=massMat, ipiv=ipiv, funcValue=funcValue)
    res = res .AND. (tsize .EQ. MAX(p - 1, 0))
    xa = xij(:, edgeCon(1, iedge))
    xb = xij(:, edgeCon(2, iedge))
    DO k = 1, tsize
      kk = k
      IF (reversed(iedge)) kk = tsize + 1 - k
      t = REAL(kk, DFP) / REAL(p, DFP)
      want = Fx(xa + t * (xb - xa))
      res = res .AND. ABS(ans(k) - want) .LT. tol
    END DO
  END DO
END FUNCTION AllEdges

FUNCTION UnitConstant() RESULT(res)
  LOGICAL :: res
  INTEGER(I4B) :: iedge, tsize
  res = .TRUE.
  DO iedge = 1, 6
    CALL obj%GetEdgeDOFValue( &
      xij=xij, localEdgeNumber=iedge, ans=ans, tsize=tsize, &
      massMat=massMat, ipiv=ipiv, funcValue=funcValue)
    res = res .AND. (tsize .EQ. MAX(p - 1, 0))
    res = res .AND. ALL(ABS(ans(1:tsize) - 1.0_DFP) .LT. tol)
  END DO
END FUNCTION UnitConstant

FUNCTION Fx(x) RESULT(res)
  REAL(DFP), INTENT(IN) :: x(3)
  REAL(DFP) :: res
  res = (1.0_DFP + DOT_PRODUCT(c, x))**p
END FUNCTION Fx

SUBROUTINE F(args, nargs, ans)
  REAL(DFP), INTENT(IN) :: args(:)
  INTEGER(I4B), INTENT(IN) :: nargs
  REAL(DFP), INTENT(INOUT) :: ans
  ans = Fx(args(1:3))
END SUBROUTINE F

END PROGRAM main
