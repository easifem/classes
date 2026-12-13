!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing Deallocate of AbstractFunction3D_ (func_Deallocate3)
!
! AbstractFunction3D_ is abstract. The helper module below defines
! Sum3D_, a concrete child with f(x, y, z) = x + y + z.

MODULE Deallocate_test_3_Helper
USE AbstractFunction_Class, ONLY: AbstractFunction3D_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
IMPLICIT NONE
PRIVATE

PUBLIC :: Sum3D_

TYPE, EXTENDS(AbstractFunction3D_) :: Sum3D_
CONTAINS
  PROCEDURE, PASS(obj) :: EvalScalar => sm_EvalScalar
  PROCEDURE, PASS(obj) :: EvalGradient => sm_EvalGradient
END TYPE Sum3D_

CONTAINS

ELEMENTAL FUNCTION sm_EvalScalar(obj, x, y, z) RESULT(ans)
  CLASS(Sum3D_), INTENT(IN) :: obj
  REAL(DFP), INTENT(IN) :: x
  REAL(DFP), INTENT(IN) :: y
  REAL(DFP), INTENT(IN) :: z
  REAL(DFP) :: ans
  ans = x + y + z
END FUNCTION sm_EvalScalar

ELEMENTAL FUNCTION sm_EvalGradient(obj, x, y, z, dim) RESULT(ans)
  CLASS(Sum3D_), INTENT(IN) :: obj
  REAL(DFP), INTENT(IN) :: x
  REAL(DFP), INTENT(IN) :: y
  REAL(DFP), INTENT(IN) :: z
  INTEGER(I4B), INTENT(IN) :: dim
  REAL(DFP) :: ans
  ans = 1.0_DFP
END FUNCTION sm_EvalGradient

END MODULE Deallocate_test_3_Helper

PROGRAM main
USE AbstractFunction_Class, ONLY: AbstractFunction3DDeallocate
USE BaseType, ONLY: math => TypeMathOpt
USE Deallocate_test_3_Helper, ONLY: Sum3D_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(Sum3D_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: Deallocate clears all three variable names
BLOCK
  obj%varname(1) = "x"
  obj%varname(2) = "y"
  obj%varname(3) = "z"
  CALL obj%DEALLOCATE()
  CALL OK(obj%varname(1)%chars() .EQ. "", "Deallocate clears varname(1)")
  CALL OK(obj%varname(2)%chars() .EQ. "", "Deallocate clears varname(2)")
  CALL OK(obj%varname(3)%chars() .EQ. "", "Deallocate clears varname(3)")
END BLOCK

! Test 2: the generic AbstractFunction3DDeallocate does the same
BLOCK
  obj%varname(1) = "r"
  obj%varname(2) = "s"
  obj%varname(3) = "t"
  CALL AbstractFunction3DDeallocate(obj)
  CALL OK(obj%varname(1)%chars() .EQ. "" .AND. &
          obj%varname(2)%chars() .EQ. "" .AND. &
          obj%varname(3)%chars() .EQ. "", &
          "AbstractFunction3DDeallocate clears varname")
END BLOCK

! Test 3: the object can be used again after Deallocate
BLOCK
  REAL(DFP) :: val
  val = obj%Eval(1.0_DFP, 2.0_DFP, 3.0_DFP)
  CALL OK(ABS(val - 6.0_DFP) .LT. 1.0E-12_DFP, &
          "Eval works after Deallocate")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
