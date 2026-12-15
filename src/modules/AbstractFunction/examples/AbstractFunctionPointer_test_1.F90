!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Testing the pointer wrappers of the abstract function types
!
! The function types are abstract. The helper module below defines one
! concrete child for each number of variables.
!
! - Square1D_ with f(x) = x**2
! - Sum2D_ with f(x, y) = x + y
! - Sum3D_ with f(x, y, z) = x + y + z
! - SumND_ with f(x) = SUM(x)

MODULE AbstractFunctionPointer_test_1_Helper
USE AbstractFunction_Class, ONLY: AbstractFunction1D_
USE AbstractFunction_Class, ONLY: AbstractFunction2D_
USE AbstractFunction_Class, ONLY: AbstractFunction3D_
USE AbstractFunction_Class, ONLY: AbstractFunctionND_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
IMPLICIT NONE
PRIVATE

PUBLIC :: Square1D_
PUBLIC :: Sum2D_
PUBLIC :: Sum3D_
PUBLIC :: SumND_

TYPE, EXTENDS(AbstractFunction1D_) :: Square1D_
CONTAINS
  PROCEDURE, PASS(obj) :: EvalScalar => sq_EvalScalar
  PROCEDURE, PASS(obj) :: EvalGradient => sq_EvalGradient
END TYPE Square1D_

TYPE, EXTENDS(AbstractFunction2D_) :: Sum2D_
CONTAINS
  PROCEDURE, PASS(obj) :: EvalScalar => s2_EvalScalar
  PROCEDURE, PASS(obj) :: EvalGradient => s2_EvalGradient
END TYPE Sum2D_

TYPE, EXTENDS(AbstractFunction3D_) :: Sum3D_
CONTAINS
  PROCEDURE, PASS(obj) :: EvalScalar => s3_EvalScalar
  PROCEDURE, PASS(obj) :: EvalGradient => s3_EvalGradient
END TYPE Sum3D_

TYPE, EXTENDS(AbstractFunctionND_) :: SumND_
CONTAINS
  PROCEDURE, PASS(obj) :: Eval => sn_Eval
  PROCEDURE, PASS(obj) :: EvalGradient => sn_EvalGradient
END TYPE SumND_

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

ELEMENTAL FUNCTION s2_EvalScalar(obj, x, y) RESULT(ans)
  CLASS(Sum2D_), INTENT(IN) :: obj
  REAL(DFP), INTENT(IN) :: x
  REAL(DFP), INTENT(IN) :: y
  REAL(DFP) :: ans
  ans = x + y
END FUNCTION s2_EvalScalar

ELEMENTAL FUNCTION s2_EvalGradient(obj, x, y, dim) RESULT(ans)
  CLASS(Sum2D_), INTENT(IN) :: obj
  REAL(DFP), INTENT(IN) :: x
  REAL(DFP), INTENT(IN) :: y
  INTEGER(I4B), INTENT(IN) :: dim
  REAL(DFP) :: ans
  ans = 1.0_DFP
END FUNCTION s2_EvalGradient

ELEMENTAL FUNCTION s3_EvalScalar(obj, x, y, z) RESULT(ans)
  CLASS(Sum3D_), INTENT(IN) :: obj
  REAL(DFP), INTENT(IN) :: x
  REAL(DFP), INTENT(IN) :: y
  REAL(DFP), INTENT(IN) :: z
  REAL(DFP) :: ans
  ans = x + y + z
END FUNCTION s3_EvalScalar

ELEMENTAL FUNCTION s3_EvalGradient(obj, x, y, z, dim) RESULT(ans)
  CLASS(Sum3D_), INTENT(IN) :: obj
  REAL(DFP), INTENT(IN) :: x
  REAL(DFP), INTENT(IN) :: y
  REAL(DFP), INTENT(IN) :: z
  INTEGER(I4B), INTENT(IN) :: dim
  REAL(DFP) :: ans
  ans = 1.0_DFP
END FUNCTION s3_EvalGradient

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

END MODULE AbstractFunctionPointer_test_1_Helper

PROGRAM main
USE AbstractFunction_Class, ONLY: AbstractFunctionPointer1D_
USE AbstractFunction_Class, ONLY: AbstractFunctionPointer2D_
USE AbstractFunction_Class, ONLY: AbstractFunctionPointer3D_
USE AbstractFunction_Class, ONLY: AbstractFunctionPointer_
USE AbstractFunction_Class, ONLY: AbstractFunctionPointerND_
USE AbstractFunctionPointer_test_1_Helper, ONLY: Square1D_
USE AbstractFunctionPointer_test_1_Helper, ONLY: Sum2D_
USE AbstractFunctionPointer_test_1_Helper, ONLY: Sum3D_
USE AbstractFunctionPointer_test_1_Helper, ONLY: SumND_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

TYPE(Square1D_), TARGET :: f1
TYPE(Sum2D_), TARGET :: f2
TYPE(Sum3D_), TARGET :: f3
TYPE(SumND_), TARGET :: fn

CALL e%SetQuietMode(math%yes)

! Test 1: an array of AbstractFunctionPointer1D_ starts with null pointers
! and each entry can point to a function
BLOCK
  TYPE(AbstractFunctionPointer1D_) :: p(3)
  CALL OK(.NOT. ASSOCIATED(p(1)%ptr), "1D: p(1) is null")
  CALL OK(.NOT. ASSOCIATED(p(2)%ptr), "1D: p(2) is null")
  CALL OK(.NOT. ASSOCIATED(p(3)%ptr), "1D: p(3) is null")
  p(2)%ptr => f1
  CALL OK(ASSOCIATED(p(2)%ptr), "1D: p(2) is associated")
  CALL OK(.NOT. ASSOCIATED(p(1)%ptr), "1D: p(1) is still null")
  CALL OK(ABS(p(2)%ptr%Eval(3.0_DFP) - 9.0_DFP) .LT. tol, &
          "1D: Eval through the pointer")
END BLOCK

! Test 2: AbstractFunctionPointer2D_
BLOCK
  TYPE(AbstractFunctionPointer2D_) :: p(2)
  CALL OK(.NOT. ASSOCIATED(p(1)%ptr), "2D: p(1) is null")
  p(1)%ptr => f2
  CALL OK(ABS(p(1)%ptr%Eval(1.0_DFP, 2.0_DFP) - 3.0_DFP) .LT. tol, &
          "2D: Eval through the pointer")
END BLOCK

! Test 3: AbstractFunctionPointer3D_
BLOCK
  TYPE(AbstractFunctionPointer3D_) :: p(2)
  REAL(DFP) :: val
  CALL OK(.NOT. ASSOCIATED(p(1)%ptr), "3D: p(1) is null")
  p(1)%ptr => f3
  val = p(1)%ptr%Eval(1.0_DFP, 2.0_DFP, 3.0_DFP)
  CALL OK(ABS(val - 6.0_DFP) .LT. tol, "3D: Eval through the pointer")
END BLOCK

! Test 4: AbstractFunctionPointerND_
BLOCK
  TYPE(AbstractFunctionPointerND_) :: p(2)
  REAL(DFP) :: val
  CALL OK(.NOT. ASSOCIATED(p(1)%ptr), "ND: p(1) is null")
  p(1)%ptr => fn
  val = p(1)%ptr%Eval([1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP])
  CALL OK(ABS(val - 10.0_DFP) .LT. tol, "ND: Eval through the pointer")
END BLOCK

! Test 5: AbstractFunctionPointer_ holds functions of any kind
BLOCK
  TYPE(AbstractFunctionPointer_) :: p(2)
  CALL OK(.NOT. ASSOCIATED(p(1)%ptr), "parent: p(1) is null")
  CALL OK(.NOT. ASSOCIATED(p(2)%ptr), "parent: p(2) is null")
  p(1)%ptr => f1
  p(2)%ptr => f2
  f1%varname = "x"
  CALL p(1)%ptr%DEALLOCATE()
  CALL OK(f1%varname%chars() .EQ. "", &
          "parent: Deallocate through the pointer")
  CALL OK(ASSOCIATED(p(2)%ptr), "parent: p(2) is associated")
END BLOCK
END PROGRAM main
