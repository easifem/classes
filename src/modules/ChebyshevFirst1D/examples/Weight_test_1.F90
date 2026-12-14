!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Evaluate the Chebyshev weight 1/sqrt(1 - x^2)
!
! Weight returns 1/sqrt(1 - x^2) inside (-1, 1).
! At the end points x = -1 and x = 1 the weight is infinite;
! the method returns 0 there.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ChebyshevFirst1D_Class, ONLY: ChebyshevFirst1D_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
INTEGER(I4B), PARAMETER :: n = 2
TYPE(ChebyshevFirst1D_) :: obj
REAL(DFP) :: coeff(0:n - 1, 2), scale(0:n - 1, 2)

CALL e%SetQuietMode(math%yes)

CALL obj%GetCoeffScale(n=n, coeff=coeff, scale=scale)
CALL obj%Initiate(varname="x", n=n, coeff=coeff, scale=scale)

! Test 1: interior points
BLOCK
  CALL OK(ABS(obj%Weight(0.0_DFP) - 1.0_DFP) .LT. tol, "w(0) = 1")
  CALL OK(ABS(obj%Weight(0.6_DFP) - 1.25_DFP) .LT. tol, "w(0.6) = 1.25")
  CALL OK(ABS(obj%Weight(-0.6_DFP) - 1.25_DFP) .LT. tol, &
          "w(-0.6) = 1.25")
END BLOCK

! Test 2: elemental call on an array
BLOCK
  REAL(DFP) :: w(2)
  w = obj%Weight([0.0_DFP, 0.8_DFP])
  CALL OK(ALL(ABS(w - [1.0_DFP, 1.0_DFP / 0.6_DFP]) .LT. tol), &
          "elemental call")
END BLOCK

! Test 3: end points return 0
BLOCK
  CALL OK(ABS(obj%Weight(1.0_DFP)) .LT. tol, "w(1) returns 0")
  CALL OK(ABS(obj%Weight(-1.0_DFP)) .LT. tol, "w(-1) returns 0")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
