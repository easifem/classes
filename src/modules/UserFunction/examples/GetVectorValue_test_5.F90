!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: Evaluate vector functions with parsed expressions and callbacks

PROGRAM main
USE BaseType, ONLY: InterfaceVectorSubroutine
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: varopt => TypeFEVariableOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
USE UserFunction_Class, ONLY: UserFunction_
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

CALL e%SetQuietMode(math%yes)

! Test 1: Get allocates the output to numReturns
BLOCK
  TYPE(UserFunction_) :: obj
  TYPE(String) :: funcStr(2)
  REAL(DFP), ALLOCATABLE :: val(:)
  CALL obj%Initiate(name="v", returnType=varopt%vector, &
                    argType=varopt%space, numArgs=2, numReturns=2)
  funcStr(1) = "x+y"
  funcStr(2) = "x*y"
  CALL obj%SetVectorEquationParser(funcStr=funcStr, var=["x", "y"])
  ALLOCATE (val(7))
  CALL obj%Get(val=val, args=[2.0_DFP, 3.0_DFP])
  CALL OK(SIZE(val) .EQ. 2, "Get: output resized to numReturns")
  CALL OK(ALL(ABS(val - [5.0_DFP, 6.0_DFP]) .LT. tol), &
          "Get: parsed vector")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 2: GetVectorValue_ fills one column per argument tuple
BLOCK
  TYPE(UserFunction_) :: obj
  TYPE(String) :: funcStr(2)
  REAL(DFP) :: val(3, 4), args(2, 3)
  INTEGER(I4B) :: nrow, ncol
  CALL obj%Initiate(name="v", returnType=varopt%vector, &
                    argType=varopt%space, numArgs=2, numReturns=2)
  funcStr(1) = "x+y"
  funcStr(2) = "x*y"
  CALL obj%SetVectorEquationParser(funcStr=funcStr, var=["x", "y"])
  args(1, :) = [1.0_DFP, 2.0_DFP, 3.0_DFP]
  args(2, :) = [1.0_DFP, 2.0_DFP, 3.0_DFP]
  val = -1.0_DFP
  CALL obj%GetVectorValue_(val, nrow, ncol, args)
  CALL OK(nrow .EQ. 2 .AND. ncol .EQ. 3, "GetVectorValue_: dimensions")
  CALL OK(ALL(ABS(val(1, 1:3) - [2.0_DFP, 4.0_DFP, 6.0_DFP]) .LT. tol), &
          "GetVectorValue_: first component")
  CALL OK(ALL(ABS(val(2, 1:3) - [1.0_DFP, 4.0_DFP, 9.0_DFP]) .LT. tol), &
          "GetVectorValue_: second component")
  CALL OK(ALL(val(3, :) .EQ. -1.0_DFP) .AND. ALL(val(:, 4) .EQ. -1.0_DFP), &
          "GetVectorValue_: unused storage untouched")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 3: the callback sets tsize
BLOCK
  TYPE(UserFunction_) :: obj
  PROCEDURE(InterfaceVectorSubroutine), POINTER :: func => NULL()
  REAL(DFP) :: val(3)
  INTEGER(I4B) :: tsize
  CALL obj%Initiate(name="v", returnType=varopt%vector, &
                    argType=varopt%time, numArgs=1, numReturns=3)
  func => Powers
  CALL obj%SetVectorFunctionPointer(func)
  CALL obj%Get_(val=val, tsize=tsize, args=[2.0_DFP])
  CALL OK(tsize .EQ. 3, "Get_: callback tsize")
  CALL OK(ALL(ABS(val - [2.0_DFP, 4.0_DFP, 8.0_DFP]) .LT. tol), &
          "Get_: callback values")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 4: a second SetVectorEquationParser replaces the expressions
BLOCK
  TYPE(UserFunction_) :: obj
  TYPE(String) :: funcStr(2)
  REAL(DFP) :: val(2)
  INTEGER(I4B) :: tsize
  CALL obj%Initiate(name="v", returnType=varopt%vector, &
                    argType=varopt%time, numArgs=1, numReturns=2)
  funcStr(1) = "t"
  funcStr(2) = "2*t"
  CALL obj%SetVectorEquationParser(funcStr=funcStr, var=["t"])
  funcStr(1) = "3*t"
  funcStr(2) = "4*t"
  CALL obj%SetVectorEquationParser(funcStr=funcStr, var=["t"])
  CALL obj%Get_(val=val, tsize=tsize, args=[1.0_DFP])
  CALL OK(ALL(ABS(val - [3.0_DFP, 4.0_DFP]) .LT. tol), &
          "SetVectorEquationParser: expressions replaced")
  CALL obj%DEALLOCATE()
END BLOCK

CONTAINS

SUBROUTINE Powers(args, nargs, ans, tsize)
  REAL(DFP), INTENT(IN) :: args(:)
  INTEGER(I4B), INTENT(IN) :: nargs
  REAL(DFP), INTENT(INOUT) :: ans(:)
  INTEGER(I4B), INTENT(OUT) :: tsize
  tsize = 3
  ans(1) = args(nargs)
  ans(2) = args(nargs)**2
  ans(3) = args(nargs)**3
END SUBROUTINE Powers

END PROGRAM main
