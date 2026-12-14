!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: GetBaseContinuity returns the two-letter continuity code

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

! Test 1: "H1" is stored as given
BLOCK
  CALL obj%Initiate(elemType=TypeElemNameOpt%Triangle, nsd=2_I4B, &
                    baseContinuity="H1", baseInterpolation="Lagrange", &
                    order=1_I4B)
  CALL OK(obj%GetBaseContinuity() .EQ. "H1", "H1")
END BLOCK

! Test 2: only the first two letters are kept, upper-cased
BLOCK
  CALL obj%Initiate(elemType=TypeElemNameOpt%Triangle, nsd=2_I4B, &
                    baseContinuity="h1Space", &
                    baseInterpolation="Lagrange", order=1_I4B)
  CALL OK(obj%GetBaseContinuity() .EQ. "H1", "h1Space truncated")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
