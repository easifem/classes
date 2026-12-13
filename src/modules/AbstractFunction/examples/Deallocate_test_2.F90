!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing Deallocate of AbstractFunction2D_ (func_Deallocate2)
!
! AbstractFunction2D_ is abstract. The helper module below defines
! Product2D_, a concrete child with f(x, y) = x * y.

MODULE Deallocate_test_2_Helper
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

END MODULE Deallocate_test_2_Helper

PROGRAM main
USE AbstractFunction_Class, ONLY: AbstractFunction2DDeallocate
USE BaseType, ONLY: math => TypeMathOpt
USE Deallocate_test_2_Helper, ONLY: Product2D_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(Product2D_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: Deallocate clears both variable names
BLOCK
  obj%varname(1) = "x"
  obj%varname(2) = "y"
  CALL obj%DEALLOCATE()
  CALL OK(obj%varname(1)%chars() .EQ. "", "Deallocate clears varname(1)")
  CALL OK(obj%varname(2)%chars() .EQ. "", "Deallocate clears varname(2)")
END BLOCK

! Test 2: the generic AbstractFunction2DDeallocate does the same
BLOCK
  obj%varname(1) = "s"
  obj%varname(2) = "t"
  CALL AbstractFunction2DDeallocate(obj)
  CALL OK(obj%varname(1)%chars() .EQ. "" .AND. &
          obj%varname(2)%chars() .EQ. "", &
          "AbstractFunction2DDeallocate clears varname")
END BLOCK

! Test 3: the object can be used again after Deallocate
BLOCK
  CALL OK(ABS(obj%Eval(2.0_DFP, 3.0_DFP) - 6.0_DFP) .LT. 1.0E-12_DFP, &
          "Eval works after Deallocate")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
