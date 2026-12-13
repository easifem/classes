!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing Deallocate of AbstractFunction1D_ (func_Deallocate1)
!
! AbstractFunction1D_ is abstract. The helper module below defines
! Square1D_, a concrete child with f(x) = x**2.

MODULE Deallocate_test_1_Helper
USE AbstractFunction_Class, ONLY: AbstractFunction1D_
USE GlobalData, ONLY: DFP
IMPLICIT NONE
PRIVATE

PUBLIC :: Square1D_

TYPE, EXTENDS(AbstractFunction1D_) :: Square1D_
CONTAINS
  PROCEDURE, PASS(obj) :: EvalScalar => sq_EvalScalar
  PROCEDURE, PASS(obj) :: EvalGradient => sq_EvalGradient
END TYPE Square1D_

CONTAINS

RECURSIVE PURE FUNCTION sq_EvalScalar(obj, x) RESULT(ans)
  CLASS(Square1D_), INTENT(IN) :: obj
  REAL(DFP), INTENT(IN) :: x
  REAL(DFP) :: ans
  ans = x * x
END FUNCTION sq_EvalScalar

RECURSIVE PURE FUNCTION sq_EvalGradient(obj, x) RESULT(ans)
  CLASS(Square1D_), INTENT(IN) :: obj
  REAL(DFP), INTENT(IN) :: x
  REAL(DFP) :: ans
  ans = 2.0_DFP * x
END FUNCTION sq_EvalGradient

END MODULE Deallocate_test_1_Helper

PROGRAM main
USE AbstractFunction_Class, ONLY: AbstractFunction1DDeallocate
USE BaseType, ONLY: math => TypeMathOpt
USE Deallocate_test_1_Helper, ONLY: Square1D_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(Square1D_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: Deallocate clears the variable name
BLOCK
  obj%varname = "x"
  CALL OK(obj%varname%chars() .EQ. "x", "varname is x before Deallocate")
  CALL obj%DEALLOCATE()
  CALL OK(obj%varname%chars() .EQ. "", "Deallocate clears varname")
END BLOCK

! Test 2: Deallocate on an object without a name is safe
BLOCK
  CALL obj%DEALLOCATE()
  CALL OK(obj%varname%chars() .EQ. "", "second Deallocate is safe")
END BLOCK

! Test 3: the generic AbstractFunction1DDeallocate does the same
BLOCK
  obj%varname = "t"
  CALL AbstractFunction1DDeallocate(obj)
  CALL OK(obj%varname%chars() .EQ. "", &
          "AbstractFunction1DDeallocate clears varname")
END BLOCK

! Test 4: the object can be used again after Deallocate
BLOCK
  obj%varname = "y"
  CALL OK(obj%varname%chars() .EQ. "y", "varname set again")
  CALL OK(ABS(obj%Eval(3.0_DFP) - 9.0_DFP) .LT. 1.0E-12_DFP, &
          "Eval works after Deallocate")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
