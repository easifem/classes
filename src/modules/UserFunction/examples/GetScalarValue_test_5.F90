!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: Evaluate scalar functions one by one and in batches

PROGRAM main
USE BaseType, ONLY: InterfaceScalarSubroutine
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: varopt => TypeFEVariableOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE UserFunction_Class, ONLY: UserFunction_
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

CALL e%SetQuietMode(math%yes)

! Test 1: a constant function needs no arguments
BLOCK
  TYPE(UserFunction_) :: obj
  REAL(DFP) :: val
  CALL obj%Initiate(name="c", returnType=varopt%scalar, &
                    argType=varopt%constant)
  CALL obj%SetScalarConstantVal(2.5_DFP)
  CALL obj%Get(val=val)
  CALL OK(ABS(val - 2.5_DFP) .LT. tol, "Get: constant")
  val = 0.0_DFP
  CALL obj%Get_(val=val)
  CALL OK(ABS(val - 2.5_DFP) .LT. tol, "Get_: constant")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 2: a parsed expression of two variables
BLOCK
  TYPE(UserFunction_) :: obj
  REAL(DFP) :: val
  CALL obj%Initiate(name="f", returnType=varopt%scalar, &
                    argType=varopt%space, numArgs=2)
  CALL obj%SetScalarEquationParser(funcStr="x*x+y", var=["x", "y"])
  CALL obj%GetScalarValue_(val=val, args=[3.0_DFP, 1.0_DFP])
  CALL OK(ABS(val - 10.0_DFP) .LT. tol, "GetScalarValue_: expression")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 3: a batch of parsed values, one tuple per column
BLOCK
  TYPE(UserFunction_) :: obj
  REAL(DFP) :: val(5), args(2, 3)
  INTEGER(I4B) :: tsize
  CALL obj%Initiate(name="f", returnType=varopt%scalar, &
                    argType=varopt%space, numArgs=2)
  CALL obj%SetScalarEquationParser(funcStr="x*x+y", var=["x", "y"])
  args(1, :) = [1.0_DFP, 2.0_DFP, 3.0_DFP]
  args(2, :) = [0.0_DFP, 1.0_DFP, -1.0_DFP]
  val = -1.0_DFP
  CALL obj%GetScalarValue_(val=val, tsize=tsize, args=args)
  CALL OK(tsize .EQ. 3, "GetScalarValue_: batch size")
  CALL OK(ALL(ABS(val(1:3) - [1.0_DFP, 5.0_DFP, 8.0_DFP]) .LT. tol), &
          "GetScalarValue_: batch values")
  CALL OK(ALL(val(4:5) .EQ. -1.0_DFP), "GetScalarValue_: tail untouched")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 4: a batch through a Fortran callback
BLOCK
  TYPE(UserFunction_) :: obj
  PROCEDURE(InterfaceScalarSubroutine), POINTER :: func => NULL()
  REAL(DFP) :: val(2), args(1, 2)
  INTEGER(I4B) :: tsize
  CALL obj%Initiate(name="f", returnType=varopt%scalar, &
                    argType=varopt%time, numArgs=1)
  func => Square
  CALL obj%SetScalarFunctionPointer(func)
  args(1, :) = [2.0_DFP, 3.0_DFP]
  CALL obj%GetScalarValue_(val=val, tsize=tsize, args=args)
  CALL OK(tsize .EQ. 2, "GetScalarValue_: callback batch size")
  CALL OK(ALL(ABS(val - [4.0_DFP, 9.0_DFP]) .LT. tol), &
          "GetScalarValue_: callback batch values")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 5: an empty batch writes nothing
BLOCK
  TYPE(UserFunction_) :: obj
  REAL(DFP) :: val(2), args(1, 0)
  INTEGER(I4B) :: tsize
  CALL obj%Initiate(name="f", returnType=varopt%scalar, &
                    argType=varopt%time, numArgs=1)
  CALL obj%SetScalarEquationParser(funcStr="t", var=["t"])
  val = -1.0_DFP
  CALL obj%GetScalarValue_(val=val, tsize=tsize, args=args)
  CALL OK(tsize .EQ. 0, "GetScalarValue_: empty batch size")
  CALL OK(ALL(val .EQ. -1.0_DFP), "GetScalarValue_: empty batch output")
  CALL obj%DEALLOCATE()
END BLOCK

CONTAINS

SUBROUTINE Square(args, nargs, ans)
  REAL(DFP), INTENT(IN) :: args(:)
  INTEGER(I4B), INTENT(IN) :: nargs
  REAL(DFP), INTENT(INOUT) :: ans
  ans = args(nargs)**2
END SUBROUTINE Square

END PROGRAM main
