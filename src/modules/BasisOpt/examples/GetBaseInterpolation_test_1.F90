!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: GetBaseInterpolation returns the four-letter family code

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

! Test 1: "Lagrange" is stored as "LAGR"
BLOCK
  CALL obj%Initiate(elemType=TypeElemNameOpt%Line, nsd=1_I4B, &
                    baseContinuity="H1", baseInterpolation="Lagrange", &
                    order=1_I4B)
  CALL OK(obj%GetBaseInterpolation() .EQ. "LAGR", "Lagrange")
END BLOCK

! Test 2: lower-case input is upper-cased
BLOCK
  CALL obj%Initiate(elemType=TypeElemNameOpt%Line, nsd=1_I4B, &
                    baseContinuity="h1", baseInterpolation="hierarchy", &
                    cellOrder=[2_I4B], tcell=1_I4B, cellOrient=[1_I4B])
  CALL OK(obj%GetBaseInterpolation() .EQ. "HIER", "hierarchy")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
