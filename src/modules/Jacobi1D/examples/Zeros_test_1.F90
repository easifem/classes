!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing Zeros method of Jacobi1D class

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

! Legendre polynomial of order 2: zeros are -1/sqrt(3), +1/sqrt(3)
obj => Jacobi1D_Pointer(varname="x", n=2_I4B, alpha=0.0_DFP, &
                        beta=0.0_DFP)

! Test 1: number and values of the zeros
BLOCK
  REAL(DFP), ALLOCATABLE :: z(:)
  REAL(DFP) :: r
  r = 1.0_DFP / SQRT(3.0_DFP)
  z = obj%Zeros()
  CALL OK(SIZE(z) .EQ. 2, "Zeros: two zeros for order 2")
  CALL OK(ALL(ABS(z - [-r, r]) .LT. tol), "Zeros: +-1/sqrt(3)")
END BLOCK

CALL obj%DEALLOCATE()
DEALLOCATE (obj)
END PROGRAM main
