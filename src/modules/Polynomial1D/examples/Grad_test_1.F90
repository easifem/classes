!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Derivative of a 1D polynomial as a new polynomial
!
! Grad, also the operator .Grad., returns p' as a Polynomial1D_.
! For p = 1 + 2x + 3x^2 it returns 2 + 6x.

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
TYPE(Polynomial1D_) :: p

CALL e%SetQuietMode(math%yes)

p = Polynomial1D(coeff=[1.0_DFP, 2.0_DFP, 3.0_DFP], &
                 degree=[0_I4B, 1_I4B, 2_I4B], varname="x")

! Test 1: the method Grad
BLOCK
  TYPE(Polynomial1D_) :: dp

  dp = p%Grad()
  CALL OK(ALL(dp%GetDegree() .EQ. [0_I4B, 1_I4B]), "degrees [0, 1]")
  CALL OK(ALL(ABS(dp%GetCoeff() - [2.0_DFP, 6.0_DFP]) .LT. tol), &
          "coefficients [2, 6]")
END BLOCK

! Test 2: the operator .Grad., second derivative is 6
BLOCK
  TYPE(Polynomial1D_) :: dp, d2p

  dp = .Grad.p
  d2p = .Grad.dp
  CALL OK(ABS(d2p%Eval(10.0_DFP) - 6.0_DFP) .LT. tol, "p'' is 6")
END BLOCK

! Test 3: the derivative of a constant is the zero polynomial
BLOCK
  TYPE(Polynomial1D_) :: c, dc

  c = Polynomial1D(coeff=[5.0_DFP], degree=[0_I4B], varname="x")
  dc = c%Grad()
  CALL OK(ALL(dc%GetDegree() .EQ. [0_I4B]), "degree [0]")
  CALL OK(ALL(ABS(dc%GetCoeff()) .LT. tol), "coefficient 0")
END BLOCK

CALL p%DEALLOCATE()
END PROGRAM main
