!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing Deallocate of AbstractFunctionND_ (func_DeallocateN)
!
! AbstractFunctionND_ is abstract. The helper module below defines
! SumND_, a concrete child with f(x) = SUM(x).

MODULE Deallocate_test_4_Helper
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

END MODULE Deallocate_test_4_Helper

PROGRAM main
USE AbstractFunction_Class, ONLY: AbstractFunctionNDDeallocate
USE BaseType, ONLY: math => TypeMathOpt
USE Deallocate_test_4_Helper, ONLY: SumND_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(SumND_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: Deallocate deallocates the variable names
BLOCK
  ALLOCATE (obj%varname(4))
  obj%varname(1) = "x1"
  obj%varname(2) = "x2"
  obj%varname(3) = "x3"
  obj%varname(4) = "x4"
  CALL obj%DEALLOCATE()
  CALL OK(.NOT. ALLOCATED(obj%varname), "Deallocate frees varname")
END BLOCK

! Test 2: Deallocate when varname is not allocated is safe
BLOCK
  CALL obj%DEALLOCATE()
  CALL OK(.NOT. ALLOCATED(obj%varname), "second Deallocate is safe")
END BLOCK

! Test 3: the generic AbstractFunctionNDDeallocate does the same
BLOCK
  ALLOCATE (obj%varname(2))
  obj%varname(1) = "s"
  obj%varname(2) = "t"
  CALL AbstractFunctionNDDeallocate(obj)
  CALL OK(.NOT. ALLOCATED(obj%varname), &
          "AbstractFunctionNDDeallocate frees varname")
END BLOCK

! Test 4: the object can be used again after Deallocate
BLOCK
  REAL(DFP) :: val
  val = obj%Eval([1.0_DFP, 2.0_DFP, 3.0_DFP])
  CALL OK(ABS(val - 6.0_DFP) .LT. 1.0E-12_DFP, &
          "Eval works after Deallocate")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
