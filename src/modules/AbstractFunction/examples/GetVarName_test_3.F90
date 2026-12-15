!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing GetVarName of AbstractFunction3D_ (func_GetVarName3)
!
! AbstractFunction3D_ is abstract. The helper module below defines
! Sum3D_, a concrete child with f(x, y, z) = x + y + z.

MODULE GetVarName_test_3_Helper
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

END MODULE GetVarName_test_3_Helper

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GetVarName_test_3_Helper, ONLY: Sum3D_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(Sum3D_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: GetVarName returns the three names in order
BLOCK
  TYPE(String) :: names(3)
  obj%varname(1) = "x"
  obj%varname(2) = "y"
  obj%varname(3) = "z"
  names = obj%GetVarName()
  CALL OK(names(1)%chars() .EQ. "x", "GetVarName(1) is x")
  CALL OK(names(2)%chars() .EQ. "y", "GetVarName(2) is y")
  CALL OK(names(3)%chars() .EQ. "z", "GetVarName(3) is z")
END BLOCK

! Test 2: GetVarName returns empty names after Deallocate
BLOCK
  TYPE(String) :: names(3)
  CALL obj%DEALLOCATE()
  names = obj%GetVarName()
  CALL OK(names(1)%chars() .EQ. "" .AND. &
          names(2)%chars() .EQ. "" .AND. &
          names(3)%chars() .EQ. "", &
          "GetVarName is empty after Deallocate")
END BLOCK
END PROGRAM main
