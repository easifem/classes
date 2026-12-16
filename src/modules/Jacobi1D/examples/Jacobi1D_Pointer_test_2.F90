!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing the Jacobi1D_Pointer constructor with a Legendre polynomial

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

! Legendre polynomial of order 2: alpha = beta = 0
obj => Jacobi1D_Pointer(varname="x", n=2_I4B, alpha=0.0_DFP, &
                        beta=0.0_DFP)

! Test 1: order of the polynomial
BLOCK
  CALL OK(obj%GetOrder() .EQ. 2, "Jacobi1D_Pointer: order is 2")
END BLOCK

! Test 2: value P2(0.5) = (3*0.25 - 1)/2 = -0.125
BLOCK
  REAL(DFP) :: val
  val = obj%Eval(0.5_DFP)
  CALL OK(ABS(val + 0.125_DFP) .LT. tol, &
          "Jacobi1D_Pointer: P2(0.5) = -0.125")
END BLOCK

! Test 3: the object has its lower order polynomials
BLOCK
  CALL OK(obj%isInitiated(), "Jacobi1D_Pointer: isInitiated is true")
END BLOCK

CALL obj%DEALLOCATE()
DEALLOCATE (obj)
END PROGRAM main
