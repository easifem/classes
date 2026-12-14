!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing SetJacobiParam method of Jacobi1D class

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

! Legendre polynomial of order 1, zero at 0
obj => Jacobi1D_Pointer(varname="x", n=1_I4B, alpha=0.0_DFP, &
                        beta=0.0_DFP)

! Test 1: after SetJacobiParam(alpha=1, beta=0) the methods that read
! alpha and beta use the new values. P1^(1,0) has its zero at -1/3.
BLOCK
  REAL(DFP), ALLOCATABLE :: z(:)
  CALL obj%SetJacobiParam(alpha=1.0_DFP, beta=0.0_DFP)
  z = obj%Zeros()
  CALL OK(ABS(z(1) + 1.0_DFP / 3.0_DFP) .LT. tol, &
          "SetJacobiParam: zero of P1^(1,0) is -1/3")
END BLOCK

! Test 2: the recurrence coefficient alpha_0 = (beta-alpha)/(alpha+beta+2)
BLOCK
  REAL(DFP) :: ans(0:0, 2)
  ans = obj%GetRecurrenceCoeff(n=1_I4B)
  CALL OK(ABS(ans(0, 1) + 1.0_DFP / 3.0_DFP) .LT. tol, &
          "SetJacobiParam: alpha_0 = -1/3")
END BLOCK

CALL obj%DEALLOCATE()
DEALLOCATE (obj)
END PROGRAM main
