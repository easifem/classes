!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Monomial of the derivative for a negative degree
!
! Grad returns the monomial x^(n-1) for x^n, also when n is negative.
! It drops the factor n, so GetDegree times Grad gives EvalGradient.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Monomial1D_Class, ONLY: Monomial1D
USE Monomial1D_Class, ONLY: Monomial1D_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

CALL e%SetQuietMode(math%yes)

! Test 1: Grad of x^-1 is x^-2
BLOCK
  TYPE(Monomial1D_) :: obj, ans

  obj = Monomial1D(degree=-1_I4B, varname="x")
  ans = .Grad.obj
  CALL OK(ans%GetDegree() .EQ. -2_I4B, "degree is -2")
  CALL OK(ans%varname%chars() .EQ. "x", "varname is kept")
END BLOCK

! Test 2: the degree times Grad is the derivative
BLOCK
  TYPE(Monomial1D_) :: obj, ans
  REAL(DFP) :: val
  INTEGER(I4B) :: ii

  DO ii = -2, 3
    obj = Monomial1D(degree=ii, varname="x")
    ans = obj%Grad()
    val = obj%GetDegree() * ans%Eval(2.0_DFP)
    CALL OK(ABS(val - obj%EvalGradient(2.0_DFP)) .LT. tol, &
            "degree * Grad is EvalGradient")
  END DO
END BLOCK

END PROGRAM main
