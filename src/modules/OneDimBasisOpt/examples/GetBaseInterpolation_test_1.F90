!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: GetBaseInterpolation returns the four-letter interpolation name

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE OneDimBasisOpt_Class, ONLY: OneDimBasisOpt_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(OneDimBasisOpt_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: default value is LAGR
BLOCK
  CALL OK(obj%GetBaseInterpolation() .EQ. "LAGR", "default is LAGR")
END BLOCK

! Test 2: HierarchyInterpolation becomes HIER
BLOCK
  CALL obj%Initiate(baseContinuity="H1", &
                    baseInterpolation="HierarchyInterpolation", &
                    order=2_I4B, quadratureOrder=4_I4B)
  CALL OK(obj%GetBaseInterpolation() .EQ. "HIER", "HIER")
END BLOCK

! Test 3: Orthogonal becomes ORTH
BLOCK
  CALL obj%Initiate(baseContinuity="H1", baseInterpolation="orthogonal", &
                    order=2_I4B, quadratureOrder=4_I4B)
  CALL OK(obj%GetBaseInterpolation() .EQ. "ORTH", "ORTH")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
