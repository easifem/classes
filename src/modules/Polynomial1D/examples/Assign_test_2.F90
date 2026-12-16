!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: Assign an empty polynomial to a polynomial
!
! An empty polynomial has no terms. After p = empty, p has no terms and
! no variable name. p can get new terms afterwards.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Polynomial1D_Class, ONLY: Polynomial1D
USE Polynomial1D_Class, ONLY: Polynomial1D_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(Polynomial1D_) :: p, empty

CALL e%SetQuietMode(math%yes)

! Test 1: p = empty removes all data of p
BLOCK
  p = Polynomial1D(coeff=[1.0_DFP, 2.0_DFP], degree=[1_I4B, 3_I4B], &
                   varname="x")
  p = empty
  CALL OK(SIZE(p%GetDegree()) .EQ. 0, "p = empty: no degrees")
  CALL OK(SIZE(p%GetCoeff()) .EQ. 0, "p = empty: no coefficients")
  CALL OK(p%GetOrder() .EQ. 0_I4B, "p = empty: order 0")
  CALL OK(LEN(p%varname%chars()) .EQ. 0, "p = empty: no variable name")
END BLOCK

! Test 2: an empty polynomial stays empty
BLOCK
  p = empty
  CALL OK(SIZE(p%GetDegree()) .EQ. 0, "empty = empty: no degrees")
END BLOCK

! Test 3: p takes new terms after p = empty
BLOCK
  p = Polynomial1D(coeff=[4.0_DFP], degree=[2_I4B], varname="y")
  CALL OK(ALL(p%GetDegree() .EQ. [2_I4B]), "new terms: degree 2")
  CALL OK(ABS(p%Eval(2.0_DFP) - 16.0_DFP) .LT. tol, "new terms: p(2) is 16")
  CALL OK(p%varname%chars() .EQ. "y", "new terms: variable name is y")
END BLOCK

CALL p%DEALLOCATE()

END PROGRAM main
