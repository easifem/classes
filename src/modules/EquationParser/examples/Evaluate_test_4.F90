!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Chains of one operator in an EquationParser expression
!
! A chain of powers groups from right to left, as in Fortran:
! 2^3^2 is 2^(3^2) = 512. Brackets change the order. Chains of - and /
! group from left to right. All checks use x = 2, y = 3 and z = 2.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE EquationParser_Class, ONLY: EquationParser_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

CALL e%SetQuietMode(math%yes)

! Test 1: a chain of powers groups from right to left
BLOCK
  CALL OK(ABS(EvalXYZ("2**3**2") - 512.0_DFP) .LT. tol, &
          "Evaluate: 2**3**2")
  CALL OK(ABS(EvalXYZ("x^y^z") - 512.0_DFP) .LT. tol, "Evaluate: x^y^z")
  CALL OK(ABS(EvalXYZ("x^z^y^1") - 256.0_DFP) .LT. tol, &
          "Evaluate: x^z^y^1")
END BLOCK

! Test 2: brackets set the order
BLOCK
  CALL OK(ABS(EvalXYZ("(x^y)^z") - 64.0_DFP) .LT. tol, &
          "Evaluate: (x^y)^z")
  CALL OK(ABS(EvalXYZ("x^(y^z)") - 512.0_DFP) .LT. tol, &
          "Evaluate: x^(y^z)")
  CALL OK(ABS(EvalXYZ("(x+1)^(y-1)^(z+1)") - 6561.0_DFP) .LT. tol, &
          "Evaluate: (x+1)^(y-1)^(z+1)")
END BLOCK

! Test 3: a chain of powers next to other operators
BLOCK
  CALL OK(ABS(EvalXYZ("-x^y^z") + 512.0_DFP) .LT. tol, &
          "Evaluate: -x^y^z")
  CALL OK(ABS(EvalXYZ("y*x^y^z+1") - 1537.0_DFP) .LT. tol, &
          "Evaluate: y*x^y^z+1")
END BLOCK

! Test 4: chains of - and / group from left to right
BLOCK
  CALL OK(ABS(EvalXYZ("x-y-z") + 3.0_DFP) .LT. tol, "Evaluate: x-y-z")
  CALL OK(ABS(EvalXYZ("12/y/z") - 2.0_DFP) .LT. tol, "Evaluate: 12/y/z")
END BLOCK

CONTAINS

! Initiate a parser with x, y and z, and evaluate expr at (2, 3, 2).
FUNCTION EvalXYZ(expr) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: expr
  !! expression
  REAL(DFP) :: ans
  !! value of the expression
  TYPE(EquationParser_) :: parser

  CALL parser%Initiate(funcStr=expr, var=["x", "y", "z"])
  ans = parser%Evaluate([2.0_DFP, 3.0_DFP, 2.0_DFP])
  CALL parser%DEALLOCATE()
END FUNCTION EvalXYZ

END PROGRAM main
