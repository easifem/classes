!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Derivatives of a Chebyshev series
!
! GradientEvalSum(n, x, coeff) returns the first derivative of
! f(x) = sum_{k=0}^{n} coeff(k) T_k(x).
! GradientEvalSum(n, x, coeff, k) returns the k-th derivative.
! With coeff = [1, 2, 3]: f = 6x^2 + 2x - 2, f' = 12x + 2, f'' = 12.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE Chebyshev1Space1D_Class, ONLY: Chebyshev1Space1D
USE Chebyshev1Space1D_Class, ONLY: Chebyshev1Space1D_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
INTEGER(I4B), PARAMETER :: n = 2
REAL(DFP), PARAMETER :: coeff(0:n) = [1.0_DFP, 2.0_DFP, 3.0_DFP]
TYPE(Chebyshev1Space1D_) :: obj

CALL e%SetQuietMode(math%yes)
obj = Chebyshev1Space1D()

! Test 1: first derivative at one point
BLOCK
  CALL OK(ABS(obj%GradientEvalSum(n=n, x=0.5_DFP, coeff=coeff) &
              - 8.0_DFP) .LT. tol, "f'(0.5) = 8")
END BLOCK

! Test 2: first derivative at several points
BLOCK
  REAL(DFP) :: ans(2)
  ans = obj%GradientEvalSum(n=n, x=[0.5_DFP, 1.0_DFP], coeff=coeff)
  CALL OK(ALL(ABS(ans - [8.0_DFP, 14.0_DFP]) .LT. tol), &
          "f'(0.5) = 8, f'(1) = 14")
END BLOCK

! Test 3: second derivative at one point
BLOCK
  CALL OK(ABS(obj%GradientEvalSum(n=n, x=0.3_DFP, coeff=coeff, &
                                  k=2_I4B) - 12.0_DFP) .LT. tol, &
          "f''(0.3) = 12")
END BLOCK

! Test 4: k-th derivative at several points
BLOCK
  REAL(DFP) :: ans(2)
  ans = obj%GradientEvalSum(n=n, x=[0.5_DFP, 1.0_DFP], coeff=coeff, &
                            k=1_I4B)
  CALL OK(ALL(ABS(ans - [8.0_DFP, 14.0_DFP]) .LT. tol), &
          "k = 1 gives f'")
  ans = obj%GradientEvalSum(n=n, x=[0.5_DFP, 1.0_DFP], coeff=coeff, &
                            k=2_I4B)
  CALL OK(ALL(ABS(ans - 12.0_DFP) .LT. tol), "k = 2 gives f'' = 12")
END BLOCK

END PROGRAM main
