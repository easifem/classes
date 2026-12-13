!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: SetTotalDOF overwrites the stored DOF count only

PROGRAM main
USE BaseType, ONLY: TypeElemNameOpt
USE BaseType, ONLY: math => TypeMathOpt
USE BasisOpt_Class, ONLY: BasisOpt_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE
TYPE(BasisOpt_) :: obj
INTEGER(I4B) :: order

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(elemType=TypeElemNameOpt%Line, nsd=1_I4B, &
                  baseContinuity="H1", baseInterpolation="Lagrange", &
                  order=2_I4B)

! Test 1: the new count is returned by GetTotalDOF
BLOCK
  CALL OK(obj%GetTotalDOF() .EQ. 3_I4B, "count after Initiate")
  CALL obj%SetTotalDOF(tdof=7_I4B)
  CALL OK(obj%GetTotalDOF() .EQ. 7_I4B, "count after SetTotalDOF")
END BLOCK

! Test 2: the order is not changed
BLOCK
  CALL obj%GetParam(order=order)
  CALL OK(order .EQ. 2_I4B, "order unchanged")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
