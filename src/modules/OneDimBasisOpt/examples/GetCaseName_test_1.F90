!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: GetCaseName joins continuity and interpolation names

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE OneDimBasisOpt_Class, ONLY: OneDimBasisOpt_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(OneDimBasisOpt_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: H1 Lagrange
BLOCK
  CALL obj%Initiate(baseContinuity="H1", baseInterpolation="Lagrange", &
                    order=1_I4B, quadratureOrder=2_I4B)
  CALL OK(obj%GetCaseName() .EQ. "H1LAGR", "H1LAGR")
END BLOCK

! Test 2: DG Hierarchy
BLOCK
  CALL obj%Initiate(baseContinuity="DG", baseInterpolation="Hierarchy", &
                    order=1_I4B, quadratureOrder=2_I4B)
  CALL OK(obj%GetCaseName() .EQ. "DGHIER", "DGHIER")
  CALL OK(LEN(obj%GetCaseName()) .EQ. 6_I4B, "length is 6")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
