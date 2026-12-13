!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: GetEdgeOrder copies the active edge orders

PROGRAM main
USE BaseType, ONLY: TypeElemNameOpt
USE BaseType, ONLY: math => TypeMathOpt
USE BasisOpt_Class, ONLY: BasisOpt_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE
TYPE(BasisOpt_) :: obj
INTEGER(I4B) :: edge(12), tsize

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(elemType=TypeElemNameOpt%Quadrangle, nsd=2_I4B, &
                  baseContinuity="H1", baseInterpolation="Lagrange", &
                  order=1_I4B)

! Test 1: before any SetEdgeOrder the active size is zero
BLOCK
  CALL obj%GetEdgeOrder(ans=edge, tsize=tsize)
  CALL OK(tsize .EQ. 0_I4B, "no active edges")
END BLOCK

! Test 2: values set by SetEdgeOrder come back
BLOCK
  CALL obj%SetEdgeOrder(edgeOrder=[1_I4B, 2_I4B, 3_I4B, 4_I4B], &
                        tEdge=4_I4B)
  edge = -1_I4B
  CALL obj%GetEdgeOrder(ans=edge, tsize=tsize)
  CALL OK(tsize .EQ. 4_I4B, "four active edges")
  CALL OK(ALL(edge(1:4) .EQ. [1_I4B, 2_I4B, 3_I4B, 4_I4B]), "edge values")
  CALL OK(ALL(edge(5:) .EQ. -1_I4B), "entries past tsize untouched")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
