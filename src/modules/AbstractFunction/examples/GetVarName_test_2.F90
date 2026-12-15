!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing GetVarName of AbstractFunction2D_ (func_GetVarName2)
!
! AbstractFunction2D_ is abstract. The helper module below defines
! Product2D_, a concrete child with f(x, y) = x * y.

MODULE GetVarName_test_2_Helper
USE AbstractFunction_Class, ONLY: AbstractFunction2D_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
IMPLICIT NONE
PRIVATE

PUBLIC :: Product2D_

TYPE, EXTENDS(AbstractFunction2D_) :: Product2D_
CONTAINS
  PROCEDURE, PASS(obj) :: EvalScalar => pr_EvalScalar
  PROCEDURE, PASS(obj) :: EvalGradient => pr_EvalGradient
END TYPE Product2D_

CONTAINS

ELEMENTAL FUNCTION pr_EvalScalar(obj, x, y) RESULT(ans)
  CLASS(Product2D_), INTENT(IN) :: obj
  REAL(DFP), INTENT(IN) :: x
  REAL(DFP), INTENT(IN) :: y
  REAL(DFP) :: ans
  ans = x * y
END FUNCTION pr_EvalScalar

ELEMENTAL FUNCTION pr_EvalGradient(obj, x, y, dim) RESULT(ans)
  CLASS(Product2D_), INTENT(IN) :: obj
  REAL(DFP), INTENT(IN) :: x
  REAL(DFP), INTENT(IN) :: y
  INTEGER(I4B), INTENT(IN) :: dim
  REAL(DFP) :: ans
  IF (dim .EQ. 1) THEN
    ans = y
  ELSE
    ans = x
  END IF
END FUNCTION pr_EvalGradient

END MODULE GetVarName_test_2_Helper

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GetVarName_test_2_Helper, ONLY: Product2D_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(Product2D_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: GetVarName returns both names in order
BLOCK
  TYPE(String) :: names(2)
  obj%varname(1) = "x"
  obj%varname(2) = "y"
  names = obj%GetVarName()
  CALL OK(names(1)%chars() .EQ. "x", "GetVarName(1) is x")
  CALL OK(names(2)%chars() .EQ. "y", "GetVarName(2) is y")
END BLOCK

! Test 2: GetVarName returns empty names after Deallocate
BLOCK
  TYPE(String) :: names(2)
  CALL obj%DEALLOCATE()
  names = obj%GetVarName()
  CALL OK(names(1)%chars() .EQ. "" .AND. names(2)%chars() .EQ. "", &
          "GetVarName is empty after Deallocate")
END BLOCK
END PROGRAM main
