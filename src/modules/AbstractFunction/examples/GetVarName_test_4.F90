!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing GetVarName of AbstractFunctionND_ (func_GetVarNameN)
!
! AbstractFunctionND_ is abstract. The helper module below defines
! SumND_, a concrete child with f(x) = SUM(x).

MODULE GetVarName_test_4_Helper
USE AbstractFunction_Class, ONLY: AbstractFunctionND_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
IMPLICIT NONE
PRIVATE

PUBLIC :: SumND_

TYPE, EXTENDS(AbstractFunctionND_) :: SumND_
CONTAINS
  PROCEDURE, PASS(obj) :: Eval => sn_Eval
  PROCEDURE, PASS(obj) :: EvalGradient => sn_EvalGradient
END TYPE SumND_

CONTAINS

PURE FUNCTION sn_Eval(obj, x) RESULT(ans)
  CLASS(SumND_), INTENT(IN) :: obj
  REAL(DFP), INTENT(IN) :: x(:)
  REAL(DFP) :: ans
  ans = SUM(x)
END FUNCTION sn_Eval

PURE FUNCTION sn_EvalGradient(obj, x, dim) RESULT(ans)
  CLASS(SumND_), INTENT(IN) :: obj
  REAL(DFP), INTENT(IN) :: x(:)
  INTEGER(I4B), INTENT(IN) :: dim
  REAL(DFP) :: ans
  ans = 1.0_DFP
END FUNCTION sn_EvalGradient

END MODULE GetVarName_test_4_Helper

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GetVarName_test_4_Helper, ONLY: SumND_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(SumND_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: GetVarName returns all names in order
BLOCK
  TYPE(String), ALLOCATABLE :: names(:)
  ALLOCATE (obj%varname(4))
  obj%varname(1) = "x1"
  obj%varname(2) = "x2"
  obj%varname(3) = "x3"
  obj%varname(4) = "x4"
  names = obj%GetVarName()
  CALL OK(SIZE(names) .EQ. 4, "GetVarName returns 4 names")
  CALL OK(names(1)%chars() .EQ. "x1", "GetVarName(1) is x1")
  CALL OK(names(4)%chars() .EQ. "x4", "GetVarName(4) is x4")
END BLOCK

! Test 2: GetVarName returns a zero-size array when varname is not
! allocated
BLOCK
  TYPE(String), ALLOCATABLE :: names(:)
  CALL obj%DEALLOCATE()
  names = obj%GetVarName()
  CALL OK(ALLOCATED(names), "result is allocated")
  CALL OK(SIZE(names) .EQ. 0, "GetVarName returns zero names")
END BLOCK
END PROGRAM main
