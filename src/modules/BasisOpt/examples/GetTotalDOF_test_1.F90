!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: GetTotalDOF for Lagrange and hierarchical bases

PROGRAM main
USE BaseType, ONLY: TypeElemNameOpt
USE BaseType, ONLY: math => TypeMathOpt
USE BasisOpt_Class, ONLY: BasisOpt_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE
TYPE(BasisOpt_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: cubic Lagrange line has order + 1 = 4 DOFs
BLOCK
  CALL obj%Initiate(elemType=TypeElemNameOpt%Line, nsd=1_I4B, &
                    baseContinuity="H1", baseInterpolation="Lagrange", &
                    order=3_I4B)
  CALL OK(obj%GetTotalDOF() .EQ. 4_I4B, "cubic Lagrange line")
END BLOCK

! Test 2: quadratic Lagrange quadrangle has 3 * 3 = 9 DOFs
BLOCK
  CALL obj%Initiate(elemType=TypeElemNameOpt%Quadrangle, nsd=2_I4B, &
                    baseContinuity="H1", baseInterpolation="Lagrange", &
                    order=2_I4B)
  CALL OK(obj%GetTotalDOF() .EQ. 9_I4B, "quadratic Lagrange quadrangle")
END BLOCK

! Test 3: hierarchical triangle with all orders 2 has 6 DOFs
! 3 vertices + 3 edges * (2 - 1) + 0 interior
BLOCK
  CALL obj%Initiate(elemType=TypeElemNameOpt%Triangle, nsd=2_I4B, &
                    baseContinuity="H1", baseInterpolation="Hierarchy", &
                    cellOrder=[2_I4B], tcell=2_I4B, &
                    cellOrient=[1_I4B, 2_I4B, 3_I4B], &
                    faceOrder=RESHAPE([2_I4B], [1, 1]), &
                    faceOrient=RESHAPE([1_I4B], [1, 1]), tface=3_I4B)
  CALL OK(obj%GetTotalDOF() .EQ. 6_I4B, "quadratic hierarchical triangle")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
