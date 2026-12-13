!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Squared weighted norms of T_0 to T_n
!
! GetNormSqr2(n) returns h_0, ..., h_n, indexed from 0.
! h_0 = pi and h_k = pi/2 for k >= 1.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE Chebyshev1Space1D_Class, ONLY: Chebyshev1Space1D
USE Chebyshev1Space1D_Class, ONLY: Chebyshev1Space1D_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: pi
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
INTEGER(I4B), PARAMETER :: n = 3
TYPE(Chebyshev1Space1D_) :: obj

CALL e%SetQuietMode(math%yes)
obj = Chebyshev1Space1D()

! Test 1: h_0 to h_3
BLOCK
  REAL(DFP) :: ans(0:n), expected(0:n)
  expected = [pi, pi / 2.0_DFP, pi / 2.0_DFP, pi / 2.0_DFP]
  ans = obj%GetNormSqr2(n=n)
  CALL OK(ALL(ABS(ans - expected) .LT. tol), "h = pi, pi/2, pi/2, pi/2")
END BLOCK

END PROGRAM main
