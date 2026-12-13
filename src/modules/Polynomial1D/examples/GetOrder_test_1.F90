!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Order of a 1D polynomial
!
! GetOrder returns the largest degree. An empty polynomial has
! order 0.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Polynomial1D_Class, ONLY: Polynomial1D
USE Polynomial1D_Class, ONLY: Polynomial1D_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: p = 1 + x^5 + x^2 has order 5
BLOCK
  TYPE(Polynomial1D_) :: p

  p = Polynomial1D(coeff=[1.0_DFP, 1.0_DFP, 1.0_DFP], &
                   degree=[0_I4B, 5_I4B, 2_I4B], varname="x")
  CALL OK(p%GetOrder() .EQ. 5_I4B, "order is 5")
END BLOCK

! Test 2: a constant has order 0
BLOCK
  TYPE(Polynomial1D_) :: p

  p = Polynomial1D(coeff=[3.0_DFP], degree=[0_I4B], varname="x")
  CALL OK(p%GetOrder() .EQ. 0_I4B, "constant has order 0")
END BLOCK

! Test 3: an empty polynomial has order 0
BLOCK
  TYPE(Polynomial1D_) :: p

  CALL OK(p%GetOrder() .EQ. 0_I4B, "empty polynomial has order 0")
END BLOCK

END PROGRAM main
