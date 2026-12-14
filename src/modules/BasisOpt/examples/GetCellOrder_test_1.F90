!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: GetCellOrder copies the active cell orders

PROGRAM main
USE BaseType, ONLY: TypeElemNameOpt
USE BaseType, ONLY: math => TypeMathOpt
USE BasisOpt_Class, ONLY: BasisOpt_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE
TYPE(BasisOpt_) :: obj
INTEGER(I4B) :: cell(3), tsize

CALL e%SetQuietMode(math%yes)

! Test 1: hierarchical quadrangle with orders 3 and 2 in x and y
BLOCK
  CALL obj%Initiate(elemType=TypeElemNameOpt%Quadrangle, nsd=2_I4B, &
                    baseContinuity="H1", baseInterpolation="Hierarchy", &
                    cellOrder=[3_I4B, 2_I4B], tcell=2_I4B, &
                    cellOrient=[1_I4B, 1_I4B], &
                    faceOrder=RESHAPE([2_I4B], [1, 1]), &
                    faceOrient=RESHAPE([1_I4B], [1, 1]), tface=4_I4B)
  cell = -1_I4B
  CALL obj%GetCellOrder(ans=cell, tsize=tsize)
  CALL OK(tsize .EQ. 2_I4B, "two active cell orders")
  CALL OK(ALL(cell(1:2) .EQ. [3_I4B, 2_I4B]), "cell order values")
  CALL OK(cell(3) .EQ. -1_I4B, "entries past tsize are untouched")
END BLOCK

! Test 2: a Lagrange basis has no active cell orders
BLOCK
  CALL obj%Initiate(elemType=TypeElemNameOpt%Quadrangle, nsd=2_I4B, &
                    baseContinuity="H1", baseInterpolation="Lagrange", &
                    order=2_I4B)
  CALL obj%GetCellOrder(ans=cell, tsize=tsize)
  CALL OK(tsize .EQ. 0_I4B, "Lagrange: tsize is zero")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
