!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Display the content of OneDimBasisOpt

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE OneDimBasisOpt_Class, ONLY: OneDimBasisOpt_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(OneDimBasisOpt_) :: obj

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(baseContinuity="H1", baseInterpolation="Lagrange", &
                  order=2_I4B, quadratureOrder=4_I4B)

! Test 1: Display writes the object and returns
BLOCK
  CALL obj%Display(msg="OneDimBasisOpt:")
  CALL OK(.TRUE., "Display returns")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
