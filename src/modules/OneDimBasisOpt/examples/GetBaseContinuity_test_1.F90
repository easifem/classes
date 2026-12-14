!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: GetBaseContinuity returns the two-letter continuity name

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE OneDimBasisOpt_Class, ONLY: OneDimBasisOpt_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(OneDimBasisOpt_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: default value is H1
BLOCK
  CALL OK(obj%GetBaseContinuity() .EQ. "H1", "default is H1")
END BLOCK

! Test 2: DG given in lower case
BLOCK
  CALL obj%Initiate(baseContinuity="dg", baseInterpolation="Lagrange", &
                    order=1_I4B, quadratureOrder=2_I4B)
  CALL OK(obj%GetBaseContinuity() .EQ. "DG", "DG in upper case")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
