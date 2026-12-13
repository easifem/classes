!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Initiate an EquationParser and evaluate the expression
!
! Initiate stores the expression and the variable names, checks the
! syntax and compiles the expression. Evaluate then takes the values
! of the variables, in the order of the names given to Initiate.
! A second call to Initiate replaces the old expression.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE EquationParser_Class, ONLY: EquationParser_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(EquationParser_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: one variable
BLOCK
  REAL(DFP) :: ans
  CALL obj%Initiate(funcStr="2*x+1", var=["x"])
  ans = obj%Evaluate([3.0_DFP])
  CALL OK(ABS(ans - 7.0_DFP) .LT. tol, "Initiate: 2*x+1 at x=3")
END BLOCK

! Test 2: Evaluate can be called many times after one Initiate
BLOCK
  REAL(DFP) :: ans
  ans = obj%Evaluate([-1.0_DFP])
  CALL OK(ABS(ans + 1.0_DFP) .LT. tol, "Initiate: 2*x+1 at x=-1")
END BLOCK

! Test 3: a second Initiate replaces the expression and the variables
BLOCK
  REAL(DFP) :: ans
  CALL obj%Initiate(funcStr="x*y", var=["x", "y"])
  ans = obj%Evaluate([2.0_DFP, 5.0_DFP])
  CALL OK(ABS(ans - 10.0_DFP) .LT. tol, "Initiate: replace expression")
END BLOCK

! Test 4: values follow the order of the variable names
BLOCK
  REAL(DFP) :: ans
  CALL obj%Initiate(funcStr="x-y", var=["y", "x"])
  ans = obj%Evaluate([1.0_DFP, 5.0_DFP])
  CALL OK(ABS(ans - 4.0_DFP) .LT. tol, "Initiate: order of variables")
END BLOCK

! Test 5: names longer than one character, and blanks in the string
BLOCK
  REAL(DFP) :: ans
  CHARACTER(5) :: names(2)
  names = [CHARACTER(5) :: "alpha", "beta"]
  CALL obj%Initiate(funcStr="alpha * beta + 1", var=names)
  ans = obj%Evaluate([2.0_DFP, 3.0_DFP])
  CALL OK(ABS(ans - 7.0_DFP) .LT. tol, "Initiate: long names, blanks")
END BLOCK

! Test 6: an expression with no variable
BLOCK
  REAL(DFP) :: ans
  CALL obj%Initiate(funcStr="3", var=["t"])
  ans = obj%Evaluate([10.0_DFP])
  CALL OK(ABS(ans - 3.0_DFP) .LT. tol, "Initiate: constant expression")
END BLOCK

CALL obj%DEALLOCATE()

END PROGRAM main
