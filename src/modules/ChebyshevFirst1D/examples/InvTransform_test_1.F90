!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Inverse Chebyshev transform
!
! InvTransform(n, coeff, x) evaluates sum_{k=0}^{n} coeff(k) T_k(x).
! With coeff = [1, 2, 3]: f = 6x^2 + 2x - 2, f(0.5) = 0.5, f(-1) = 2.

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

! Test 1: one point
BLOCK
  CALL OK(ABS(obj%InvTransform(n=n, coeff=coeff, x=0.5_DFP) - 0.5_DFP) &
          .LT. tol, "f(0.5) = 0.5")
END BLOCK

! Test 2: several points
BLOCK
  REAL(DFP) :: ans(2)
  ans = obj%InvTransform(n=n, coeff=coeff, x=[0.5_DFP, -1.0_DFP])
  CALL OK(ALL(ABS(ans - [0.5_DFP, 2.0_DFP]) .LT. tol), &
          "f(0.5) = 0.5, f(-1) = 2")
END BLOCK

END PROGRAM main
