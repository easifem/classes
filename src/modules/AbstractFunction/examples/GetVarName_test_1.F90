!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing GetVarName of AbstractFunction1D_ (func_GetVarname1)
!
! AbstractFunction1D_ is abstract. The helper module below defines
! Square1D_, a concrete child with f(x) = x**2.

MODULE GetVarName_test_1_Helper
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

END MODULE GetVarName_test_1_Helper

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GetVarName_test_1_Helper, ONLY: Square1D_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(Square1D_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: GetVarName returns the stored name
BLOCK
  TYPE(String) :: name
  obj%varname = "x"
  name = obj%GetVarName()
  CALL OK(name%chars() .EQ. "x", "GetVarName returns x")
END BLOCK

! Test 2: GetVarName returns a copy, not a reference
BLOCK
  TYPE(String) :: name
  name = obj%GetVarName()
  name = "changed"
  CALL OK(obj%varname%chars() .EQ. "x", &
          "changing the result keeps varname")
END BLOCK

! Test 3: GetVarName returns an empty string after Deallocate
BLOCK
  TYPE(String) :: name
  CALL obj%DEALLOCATE()
  name = obj%GetVarName()
  CALL OK(name%chars() .EQ. "", "GetVarName is empty after Deallocate")
END BLOCK
END PROGRAM main
