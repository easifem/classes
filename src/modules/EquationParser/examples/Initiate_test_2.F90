!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Variable names that start with the name of a math function
!
! The parser reads a name as a math function only when an opening
! bracket follows it. So cost, expo, tank, absTol and sinA are valid
! variable names, and cos(cost) is the cosine of the variable cost.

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

! Test 1: the name is at the start of the expression
BLOCK
  REAL(DFP) :: ans
  CALL obj%Initiate(funcStr="cost*2", var=["cost"])
  ans = obj%Evaluate([3.0_DFP])
  CALL OK(ABS(ans - 6.0_DFP) .LT. tol, "Initiate: cost*2")
END BLOCK

! Test 2: the name is alone, and after a sign
BLOCK
  REAL(DFP) :: ans
  CALL obj%Initiate(funcStr="expo", var=["expo"])
  ans = obj%Evaluate([3.0_DFP])
  CALL OK(ABS(ans - 3.0_DFP) .LT. tol, "Initiate: expo")

  CALL obj%Initiate(funcStr="-tank", var=["tank"])
  ans = obj%Evaluate([3.0_DFP])
  CALL OK(ABS(ans + 3.0_DFP) .LT. tol, "Initiate: -tank")
END BLOCK

! Test 3: several such names in one expression
BLOCK
  REAL(DFP) :: ans
  CHARACTER(6) :: names(2)
  names = [CHARACTER(6) :: "absTol", "sinA"]
  CALL obj%Initiate(funcStr="2*(absTol-sinA)", var=names)
  ans = obj%Evaluate([5.0_DFP, 2.0_DFP])
  CALL OK(ABS(ans - 6.0_DFP) .LT. tol, "Initiate: 2*(absTol-sinA)")
END BLOCK

! Test 4: a function and a variable with a similar name
BLOCK
  REAL(DFP) :: ans, want
  CALL obj%Initiate(funcStr="cos(cost)+cost", var=["cost"])
  ans = obj%Evaluate([0.5_DFP])
  want = COS(0.5_DFP) + 0.5_DFP
  CALL OK(ABS(ans - want) .LT. tol, "Initiate: cos(cost)+cost")
END BLOCK

! Test 5: function names that start with another function name
BLOCK
  REAL(DFP) :: ans, want
  CALL obj%Initiate(funcStr="log10(x)+log(x)+sinh(x)+sin(x)", var=["x"])
  ans = obj%Evaluate([2.0_DFP])
  want = LOG10(2.0_DFP) + LOG(2.0_DFP) + SINH(2.0_DFP) + SIN(2.0_DFP)
  CALL OK(ABS(ans - want) .LT. tol, "Initiate: log10, log, sinh, sin")
END BLOCK

CALL obj%DEALLOCATE()

END PROGRAM main
