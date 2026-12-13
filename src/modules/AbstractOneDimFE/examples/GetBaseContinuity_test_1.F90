!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Read the two-letter continuity code of an element

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE OneDimLagrangeFE_Class, ONLY: OneDimLagrangeFE_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(OneDimLagrangeFE_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: H1
BLOCK
  CALL obj%Initiate(baseContinuity="H1", baseInterpolation="Lagrange", &
                    order=1_I4B)
  CALL OK(obj%GetBaseContinuity() .EQ. "H1", "continuity is H1")
END BLOCK

! Test 2: DG
BLOCK
  CALL obj%Initiate(baseContinuity="DG", baseInterpolation="Lagrange", &
                    order=1_I4B)
  CALL OK(obj%GetBaseContinuity() .EQ. "DG", "continuity is DG")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
