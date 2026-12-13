!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing AbstractFunctionDeallocate (func_Deallocate)
!
! func_Deallocate is the Deallocate of the root type AbstractFunction_.
! The root type has no components, so the routine does nothing. The
! children call it first in their own Deallocate. This test calls it
! on a concrete 1D child (Square1D_, f(x) = x**2) through the generic
! AbstractFunctionDeallocate.

MODULE Deallocate_test_5_Helper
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

END MODULE Deallocate_test_5_Helper

PROGRAM main
USE AbstractFunction_Class, ONLY: AbstractFunctionDeallocate
USE BaseType, ONLY: math => TypeMathOpt
USE Deallocate_test_5_Helper, ONLY: Square1D_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(Square1D_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: the root Deallocate does not touch the 1D components
BLOCK
  obj%varname = "x"
  CALL AbstractFunctionDeallocate(obj)
  CALL OK(obj%varname%chars() .EQ. "x", &
          "AbstractFunctionDeallocate keeps varname")
END BLOCK

! Test 2: the type-bound Deallocate of the child clears varname
BLOCK
  CALL obj%DEALLOCATE()
  CALL OK(obj%varname%chars() .EQ. "", "obj%Deallocate clears varname")
END BLOCK

! Test 3: the object still evaluates
BLOCK
  CALL OK(ABS(obj%EvalGradient(2.0_DFP) - 4.0_DFP) .LT. 1.0E-12_DFP, &
          "EvalGradient works after Deallocate")
END BLOCK
END PROGRAM main
