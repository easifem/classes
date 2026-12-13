!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Difference of two 1D polynomials
!
! p - q returns the polynomial whose coefficients are those of p minus
! those of q, degree by degree.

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
TYPE(Polynomial1D_) :: p, q

CALL e%SetQuietMode(math%yes)

! p = 1 + 2x, q = 3x + 4x^2
p = Polynomial1D(coeff=[1.0_DFP, 2.0_DFP], degree=[0_I4B, 1_I4B], &
                 varname="x")
q = Polynomial1D(coeff=[3.0_DFP, 4.0_DFP], degree=[1_I4B, 2_I4B], &
                 varname="x")

! Test 1: p - q = 1 - x - 4x^2
BLOCK
  TYPE(Polynomial1D_) :: ans

  ans = p - q
  CALL OK(ALL(ans%GetDegree() .EQ. [0_I4B, 1_I4B, 2_I4B]), &
          "p - q: degrees")
  CALL OK(ALL(ABS(ans%GetCoeff() - [1.0_DFP, -1.0_DFP, -4.0_DFP]) &
              .LT. tol), "p - q: coefficients")
END BLOCK

! Test 2: p - p evaluates to zero
BLOCK
  TYPE(Polynomial1D_) :: ans

  ans = p - p
  CALL OK(ABS(ans%Eval(3.0_DFP)) .LT. tol, "p - p is zero at 3")
END BLOCK

CALL p%DEALLOCATE()
CALL q%DEALLOCATE()
END PROGRAM main
