!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: SetFaceOrder stores face orders column by column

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
INTEGER(I4B) :: face(3, 4), got(3, 4), nrow, ncol
LOGICAL(LGT) :: isFaceOrder

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(elemType=TypeElemNameOpt%Quadrangle, nsd=2_I4B, &
                  baseContinuity="H1", baseInterpolation="Lagrange", &
                  order=1_I4B)

! Test 1: a full (3, 4) array, one column per edge
BLOCK
  face = 0_I4B
  face(1, :) = [1_I4B, 2_I4B, 3_I4B, 4_I4B]
  CALL obj%SetFaceOrder(faceOrder=face, tFace=4_I4B)
  CALL obj%GetFaceOrder(ans=got, nrow=nrow, ncol=ncol)
  CALL obj%GetParam(isFaceOrder=isFaceOrder)
  CALL OK(ncol .EQ. 4_I4B, "four active columns")
  CALL OK(ALL(got .EQ. face), "values copied")
  CALL OK(isFaceOrder, "flag set")
END BLOCK

! Test 2: a (1, 1) array broadcasts to all rows and columns
BLOCK
  CALL obj%SetFaceOrder(faceOrder=RESHAPE([5_I4B], [1, 1]), tFace=4_I4B)
  CALL obj%GetFaceOrder(ans=got, nrow=nrow, ncol=ncol)
  CALL OK(ALL(got .EQ. 5_I4B), "broadcast")
END BLOCK

! Test 3: no faceOrder clears the flag
BLOCK
  CALL obj%SetFaceOrder()
  CALL obj%GetParam(isFaceOrder=isFaceOrder)
  CALL OK(.NOT. isFaceOrder, "flag cleared")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
