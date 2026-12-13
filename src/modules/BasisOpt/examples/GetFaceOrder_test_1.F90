!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: GetFaceOrder copies the active face orders

PROGRAM main
USE BaseType, ONLY: TypeElemNameOpt
USE BaseType, ONLY: math => TypeMathOpt
USE BasisOpt_Class, ONLY: BasisOpt_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE
TYPE(BasisOpt_) :: obj
INTEGER(I4B) :: faceOrder(3, 3), got(3, 6), nrow, ncol

CALL e%SetQuietMode(math%yes)

! Test 1: a different order on each edge of a triangle
BLOCK
  faceOrder = 0_I4B
  faceOrder(1, :) = [2_I4B, 3_I4B, 4_I4B]

  CALL obj%Initiate(elemType=TypeElemNameOpt%Triangle, nsd=2_I4B, &
                    baseContinuity="H1", baseInterpolation="Hierarchy", &
                    cellOrder=[4_I4B], tcell=1_I4B, &
                    cellOrient=[1_I4B, 2_I4B, 3_I4B], &
                    faceOrder=faceOrder, &
                    faceOrient=RESHAPE([1_I4B], [1, 1]), tface=3_I4B)
  got = -1_I4B
  CALL obj%GetFaceOrder(ans=got, nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 3_I4B, "three rows")
  CALL OK(ncol .EQ. 3_I4B, "one column per edge")
  CALL OK(ALL(got(1, 1:3) .EQ. [2_I4B, 3_I4B, 4_I4B]), "edge orders")
  CALL OK(ALL(got(:, 4:6) .EQ. -1_I4B), "columns past ncol untouched")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
