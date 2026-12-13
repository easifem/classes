!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing InvTransform method of JacobiSpace1D class

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE JacobiSpace1D_Class, ONLY: JacobiSpace1D
USE JacobiSpace1D_Class, ONLY: JacobiSpace1D_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(JacobiSpace1D_) :: obj
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
INTEGER(I4B), PARAMETER :: n = 2
REAL(DFP), PARAMETER :: coeff(0:n) = &
                        [1.0_DFP / 3.0_DFP, 0.0_DFP, 2.0_DFP / 3.0_DFP]

CALL e%SetQuietMode(math%yes)

! Legendre space; the coefficients give f(x) = x^2
obj = JacobiSpace1D(alpha=0.0_DFP, beta=0.0_DFP)

! Test 1: one point (Orthopol_InvTransform1)
BLOCK
  REAL(DFP) :: ans
  ans = obj%InvTransform(n=n, coeff=coeff, x=0.5_DFP)
  CALL OK(ABS(ans - 0.25_DFP) .LT. tol, "InvTransform: f(0.5) = 0.25")
END BLOCK

! Test 2: several points (Orthopol_InvTransform2)
BLOCK
  REAL(DFP) :: ans(3)
  ans = obj%InvTransform(n=n, coeff=coeff, &
                         x=[-1.0_DFP, 0.0_DFP, 0.5_DFP])
  CALL OK(ALL(ABS(ans - [1.0_DFP, 0.0_DFP, 0.25_DFP]) .LT. tol), &
          "InvTransform: f at -1, 0, 0.5")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
