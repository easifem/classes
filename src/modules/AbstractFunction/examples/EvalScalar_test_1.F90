!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Evaluate functions of one variable at an array of points
!
! EvalScalar (generic name Eval) and EvalGradient of AbstractFunction1D_
! are elemental. This test calls them with arrays on three children.
!
! - Monomial1D_ with f(x) = x^3
! - Polynomial1D_ with f(x) = 1 + x + x^2
! - ChebyshevFirst1D_ with f(x) = T_3(x) = 4x^3 - 3x
!
! The setup avoids three open bugs that are not about these methods.
! The polynomial has unit coefficients, because EvalGradient of
! Polynomial1D_ ignores them (#1047). The Chebyshev polynomial is made
! with Initiate, because both of its constructors fail (#1120, #1121).

PROGRAM main
USE AbstractFunction_Class, ONLY: AbstractFunctionPointer1D_
USE BaseType, ONLY: math => TypeMathOpt
USE ChebyshevFirst1D_Class, ONLY: ChebyshevFirst1D_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Monomial1D_Class, ONLY: Monomial1D
USE Monomial1D_Class, ONLY: Monomial1D_
USE Polynomial1D_Class, ONLY: Polynomial1D
USE Polynomial1D_Class, ONLY: Polynomial1D_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), PARAMETER :: x(3) = [-1.0_DFP, 0.5_DFP, 2.0_DFP]

TYPE(Monomial1D_), TARGET :: mono
TYPE(Polynomial1D_), TARGET :: poly
TYPE(ChebyshevFirst1D_), TARGET :: cheb

CALL e%SetQuietMode(math%yes)

mono = Monomial1D(degree=3_I4B, varname="x")
poly = Polynomial1D(coeff=[1.0_DFP, 1.0_DFP, 1.0_DFP], &
                    degree=[0_I4B, 1_I4B, 2_I4B], varname="x")

BLOCK
  INTEGER(I4B), PARAMETER :: n = 3_I4B
  REAL(DFP) :: coeff(0:n - 1, 2), scale(0:n - 1, 2)
  CALL cheb%GetCoeffScale(n=n, coeff=coeff, scale=scale)
  CALL cheb%Initiate(varname="x", n=n, coeff=coeff, scale=scale)
END BLOCK

! Test 1: monomial
BLOCK
  REAL(DFP) :: ans(3)
  ans = mono%Eval(x)
  CALL OK(ALL(ABS(ans - x**3) .LT. tol), "Monomial1D_: Eval")
  ans = mono%EvalGradient(x)
  CALL OK(ALL(ABS(ans - 3.0_DFP * x**2) .LT. tol), &
          "Monomial1D_: EvalGradient")
END BLOCK

! Test 2: polynomial
BLOCK
  REAL(DFP) :: ans(3)
  ans = poly%Eval(x)
  CALL OK(ALL(ABS(ans - (1.0_DFP + x + x**2)) &
              .LT. tol), "Polynomial1D_: Eval")
  ans = poly%EvalGradient(x)
  CALL OK(ALL(ABS(ans - (1.0_DFP + 2.0_DFP * x)) .LT. tol), &
          "Polynomial1D_: EvalGradient")
END BLOCK

! Test 3: orthogonal polynomial, evaluated with the recurrence
BLOCK
  REAL(DFP) :: ans(3)
  ans = cheb%Eval(x)
  CALL OK(ALL(ABS(ans - (4.0_DFP * x**3 - 3.0_DFP * x)) .LT. tol), &
          "ChebyshevFirst1D_: Eval")
  ans = cheb%EvalGradient(x)
  CALL OK(ALL(ABS(ans - (12.0_DFP * x**2 - 3.0_DFP)) .LT. tol), &
          "ChebyshevFirst1D_: EvalGradient")
END BLOCK

! Test 4: array and scalar calls through pointers to the abstract type
BLOCK
  TYPE(AbstractFunctionPointer1D_) :: p(3)
  REAL(DFP) :: val(3), grad(3)
  INTEGER(I4B) :: ii, jj
  LOGICAL :: isok

  p(1)%ptr => mono
  p(2)%ptr => poly
  p(3)%ptr => cheb
  isok = .TRUE.

  DO ii = 1, 3
    val = p(ii)%ptr%Eval(x)
    grad = p(ii)%ptr%EvalGradient(x)
    DO jj = 1, 3
      isok = isok .AND. ABS(val(jj) - p(ii)%ptr%Eval(x(jj))) .LT. tol
      isok = isok .AND. &
             ABS(grad(jj) - p(ii)%ptr%EvalGradient(x(jj))) .LT. tol
    END DO
  END DO
  CALL OK(isok, "AbstractFunction1D_: array and scalar calls agree")
END BLOCK

! Test 5: an empty array gives an empty result
BLOCK
  REAL(DFP) :: empty(0)
  CALL OK(SIZE(mono%Eval(empty)) .EQ. 0, "Eval of an empty array")
END BLOCK

CALL mono%DEALLOCATE()
CALL poly%DEALLOCATE()
CALL cheb%DEALLOCATE()
END PROGRAM main
