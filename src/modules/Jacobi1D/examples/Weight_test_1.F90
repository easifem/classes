!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing Weight method of Jacobi1D class

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Jacobi1D_Class, ONLY: Jacobi1D_
USE Jacobi1D_Class, ONLY: Jacobi1D_Pointer
USE Test_Method, ONLY: OK
IMPLICIT NONE

CLASS(Jacobi1D_), POINTER :: obj
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

CALL e%SetQuietMode(math%yes)

! weight w(x) = (1-x)^alpha * (1+x)^beta with alpha = 1, beta = 2
obj => Jacobi1D_Pointer(varname="x", n=1_I4B, alpha=1.0_DFP, &
                        beta=2.0_DFP)

! Test 1: w(0.5) = 0.5 * 1.5**2 = 1.125
BLOCK
  REAL(DFP) :: w
  w = obj%Weight(0.5_DFP)
  CALL OK(ABS(w - 1.125_DFP) .LT. tol, "Weight: w(0.5) = 1.125")
END BLOCK

! Test 2: w(1) = 0 because of the factor (1-x)
BLOCK
  REAL(DFP) :: w
  w = obj%Weight(1.0_DFP)
  CALL OK(ABS(w) .LT. tol, "Weight: w(1) = 0")
END BLOCK

CALL obj%DEALLOCATE()
DEALLOCATE (obj)
END PROGRAM main
