!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Construct a pointer to a 1D polynomial
!
! Polynomial1D_Pointer allocates a new polynomial and returns a pointer
! to it. The caller deallocates the pointer.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Polynomial1D_Class, ONLY: Polynomial1D_
USE Polynomial1D_Class, ONLY: Polynomial1D_Pointer
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
CLASS(Polynomial1D_), POINTER :: p

CALL e%SetQuietMode(math%yes)

p => NULL()

! Test 1: p = 1 + 2x + 3x^2, given in any order
BLOCK
  p => Polynomial1D_Pointer(coeff=[2.0_DFP, 3.0_DFP, 1.0_DFP], &
                            degree=[1_I4B, 2_I4B, 0_I4B], varname="x")
  CALL OK(ASSOCIATED(p), "pointer is associated")
  CALL OK(ALL(p%GetDegree() .EQ. [0_I4B, 1_I4B, 2_I4B]), &
          "degrees sorted to [0, 1, 2]")
  CALL OK(ALL(ABS(p%GetCoeff() - [1.0_DFP, 2.0_DFP, 3.0_DFP]) &
              .LT. tol), "coefficients are [1, 2, 3]")
  CALL OK(ABS(p%Eval(1.0_DFP) - 6.0_DFP) .LT. tol, "p(1) is 6")
END BLOCK

CALL p%DEALLOCATE()
DEALLOCATE (p)

END PROGRAM main
