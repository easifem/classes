!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: GetTotalDOF returns order + 1

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE OneDimBasisOpt_Class, ONLY: OneDimBasisOpt_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(OneDimBasisOpt_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: default tdof is 0
BLOCK
  CALL OK(obj%GetTotalDOF() .EQ. 0_I4B, "default tdof is 0")
END BLOCK

! Test 2: order 3 gives 4 DOF
BLOCK
  CALL obj%Initiate(baseContinuity="H1", baseInterpolation="Lagrange", &
                    order=3_I4B, quadratureOrder=6_I4B)
  CALL OK(obj%GetTotalDOF() .EQ. 4_I4B, "tdof is 4")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
