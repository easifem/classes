!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Display an empty and an initiated element

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE OneDimLagrangeFE_Class, ONLY: OneDimLagrangeFE_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(OneDimLagrangeFE_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: an empty element prints only its flag
BLOCK
  CALL obj%Display(msg="empty element:")
  CALL OK(.TRUE., "Display of an empty element runs")
END BLOCK

! Test 2: an initiated element prints its options
BLOCK
  CALL obj%Initiate(baseContinuity="H1", baseInterpolation="Lagrange", &
                    order=2_I4B)
  CALL obj%Display(msg="order 2 Lagrange element:")
  CALL OK(.TRUE., "Display of an initiated element runs")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
