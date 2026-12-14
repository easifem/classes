!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Zeros of T_n from the Chebyshev space
!
! GetZeros(n) returns the n zeros of T_n in increasing order.
! For n = 2 they are -1/sqrt(2) and 1/sqrt(2).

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
TYPE(Chebyshev1Space1D_) :: obj

CALL e%SetQuietMode(math%yes)
obj = Chebyshev1Space1D()

! Test 1: zeros of T_2
BLOCK
  REAL(DFP) :: z(2), r
  r = 1.0_DFP / SQRT(2.0_DFP)
  z = obj%GetZeros(n=2_I4B)
  CALL OK(ALL(ABS(z - [-r, r]) .LT. tol), "zeros of T_2 are -+1/sqrt(2)")
END BLOCK

! Test 2: T_5 vanishes at its zeros
BLOCK
  REAL(DFP) :: z(5)
  z = obj%GetZeros(n=5_I4B)
  CALL OK(ALL(ABS(obj%Eval(n=5_I4B, x=z)) .LT. tol), "T_5(z) = 0")
END BLOCK

END PROGRAM main
