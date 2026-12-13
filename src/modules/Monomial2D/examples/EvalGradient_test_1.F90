!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Partial derivative of a 2D monomial at a point
!
! EvalGradient(x, y, dim) returns d/dx (dim = 1) or d/dy (dim = 2)
! of x**n1 * y**n2:
!
!   d/dx = n1 * x**(n1-1) * y**n2
!   d/dy = n2 * x**n1 * y**(n2-1)

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE Monomial2D_Class, ONLY: Monomial2D_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(Monomial2D_) :: obj

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(n1=2, n2=3, varname1="x", varname2="y")

! Test 1: d/dx of x^2 y^3 at (2, 1) is 2 * 2 * 1 = 4
BLOCK
  REAL(DFP) :: ans
  ans = obj%EvalGradient(x=2.0_DFP, y=1.0_DFP, dim=1)
  CALL OK(ABS(ans - 4.0_DFP) .LT. tol, "d/dx at (2, 1)")
END BLOCK

! Test 2: d/dy of x^2 y^3 at (2, 1) is 3 * 4 * 1 = 12
BLOCK
  REAL(DFP) :: ans
  ans = obj%EvalGradient(x=2.0_DFP, y=1.0_DFP, dim=2)
  CALL OK(ABS(ans - 12.0_DFP) .LT. tol, "d/dy at (2, 1)")
END BLOCK

! Test 3: the derivative along a variable of power 0 is zero
BLOCK
  TYPE(Monomial2D_) :: f
  REAL(DFP) :: ans
  CALL f%Initiate(n1=0, n2=2, varname1="x", varname2="y")
  ans = f%EvalGradient(x=3.0_DFP, y=2.0_DFP, dim=1)
  CALL OK(ABS(ans) .LT. tol, "d/dx of y^2 is 0")
  ans = f%EvalGradient(x=3.0_DFP, y=2.0_DFP, dim=2)
  CALL OK(ABS(ans - 4.0_DFP) .LT. tol, "d/dy of y^2 at y = 2 is 4")
END BLOCK

END PROGRAM main
