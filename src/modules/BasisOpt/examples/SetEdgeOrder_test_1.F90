!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: SetEdgeOrder stores edge orders and broadcasts a scalar

PROGRAM main
USE BaseType, ONLY: TypeElemNameOpt
USE BaseType, ONLY: math => TypeMathOpt
USE BasisOpt_Class, ONLY: BasisOpt_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK
IMPLICIT NONE
TYPE(BasisOpt_) :: obj
INTEGER(I4B) :: edge(12), tsize
LOGICAL(LGT) :: isEdgeOrder

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(elemType=TypeElemNameOpt%Quadrangle, nsd=2_I4B, &
                  baseContinuity="H1", baseInterpolation="Lagrange", &
                  order=1_I4B)

! Test 1: one value broadcasts over tEdge entries
BLOCK
  CALL obj%SetEdgeOrder(edgeOrder=[2_I4B], tEdge=4_I4B)
  CALL obj%GetEdgeOrder(ans=edge, tsize=tsize)
  CALL obj%GetParam(isEdgeOrder=isEdgeOrder)
  CALL OK(tsize .EQ. 4_I4B, "broadcast: tsize")
  CALL OK(ALL(edge(1:4) .EQ. 2_I4B), "broadcast: values")
  CALL OK(isEdgeOrder, "broadcast: flag set")
END BLOCK

! Test 2: without tEdge the previous active size is kept
BLOCK
  CALL obj%SetEdgeOrder(edgeOrder=[5_I4B, 6_I4B, 7_I4B, 8_I4B])
  CALL obj%GetEdgeOrder(ans=edge, tsize=tsize)
  CALL OK(tsize .EQ. 4_I4B, "kept tsize")
  CALL OK(ALL(edge(1:4) .EQ. [5_I4B, 6_I4B, 7_I4B, 8_I4B]), "new values")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
