!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: Evaluate a matrix function given by one expression per entry

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: varopt => TypeFEVariableOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
USE UserFunction_Class, ONLY: UserFunction_
IMPLICIT NONE

TYPE(UserFunction_) :: obj
TYPE(String) :: funcStr(2, 2)
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(name="m", returnType=varopt%matrix, &
                  argType=varopt%space, numArgs=2, numReturns=4, &
                  returnShape=[2, 2])
funcStr(1, 1) = "x+y"
funcStr(2, 1) = "x-y"
funcStr(1, 2) = "x*y"
funcStr(2, 2) = "2*x"
CALL obj%SetMatrixEquationParser(funcStr=funcStr, var=["x", "y"])

! Test 1: Get_ evaluates every entry in column-major order
BLOCK
  REAL(DFP) :: val(2, 2), want(2, 2)
  INTEGER(I4B) :: nrow, ncol
  CALL obj%Get_(val=val, nrow=nrow, ncol=ncol, args=[3.0_DFP, 2.0_DFP])
  want = RESHAPE([5.0_DFP, 1.0_DFP, 6.0_DFP, 6.0_DFP], [2, 2])
  CALL OK(nrow .EQ. 2 .AND. ncol .EQ. 2, "Get_: parser shape")
  CALL OK(ALL(ABS(val - want) .LT. tol), "Get_: parser values")
END BLOCK

! Test 2: GetMatrixValue_ evaluates one matrix per column of args
BLOCK
  REAL(DFP) :: val(2, 2, 3), args(2, 3), want(2, 2)
  INTEGER(I4B) :: dim1, dim2, dim3, ii
  LOGICAL :: isok
  args(1, :) = [1.0_DFP, 2.0_DFP, 3.0_DFP]
  args(2, :) = [1.0_DFP, 1.0_DFP, 2.0_DFP]
  CALL obj%GetMatrixValue_(val, dim1, dim2, dim3, args)
  CALL OK(ALL([dim1, dim2, dim3] .EQ. [2, 2, 3]), &
          "GetMatrixValue_: batch dimensions")
  isok = .TRUE.
  DO ii = 1, 3
    want = Expected(args(1, ii), args(2, ii))
    isok = isok .AND. ALL(ABS(val(:, :, ii) - want) .LT. tol)
  END DO
  CALL OK(isok, "GetMatrixValue_: every plane")
END BLOCK

! Test 3: a second call replaces the expressions
BLOCK
  REAL(DFP), ALLOCATABLE :: val(:, :)
  REAL(DFP) :: want(2, 2)
  funcStr(1, 1) = "1"
  funcStr(2, 1) = "x"
  funcStr(1, 2) = "y"
  funcStr(2, 2) = "x+y"
  CALL obj%SetMatrixEquationParser(funcStr=funcStr, var=["x", "y"])
  CALL obj%Get(val=val, args=[2.0_DFP, 5.0_DFP])
  want = RESHAPE([1.0_DFP, 2.0_DFP, 5.0_DFP, 7.0_DFP], [2, 2])
  CALL OK(ALL(ABS(val - want) .LT. tol), &
          "SetMatrixEquationParser: expressions replaced")
END BLOCK

CALL obj%DEALLOCATE()

CONTAINS

!> Exact value of the first set of expressions
FUNCTION Expected(x, y) RESULT(ans)
  REAL(DFP), INTENT(IN) :: x, y
  REAL(DFP) :: ans(2, 2)
  ans(1, 1) = x + y
  ans(2, 1) = x - y
  ans(1, 2) = x * y
  ans(2, 2) = 2.0_DFP * x
END FUNCTION Expected

END PROGRAM main
