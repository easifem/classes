!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: A copy of a Lua function has its own Lua state
!
! The Lua function is Func1 of scalarfuncs.lua in the same directory. It
! returns 2*x.

PROGRAM main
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

! Test 1: the copy works after the original is cleared
BLOCK
  TYPE(UserFunction_) :: obj, copy
  REAL(DFP) :: val
  CALL SetLuaFunction(obj)
  ! This evaluation opens the Lua state of obj
  CALL obj%Get(val=val, args=[1.0_DFP])
  copy = obj
  CALL OK(copy%GetName() .EQ. "luaFunc", "Copy: name")
  CALL OK(copy%GetNumArgs() .EQ. 1, "Copy: numArgs")
  CALL obj%DEALLOCATE()
  CALL copy%Get(val=val, args=[3.0_DFP])
  CALL OK(ABS(val - 6.0_DFP) .LT. tol, "Copy: value after Deallocate")
  CALL copy%DEALLOCATE()
  CALL OK(.NOT. copy%IsInitiated(), "Copy: both objects cleared")
END BLOCK

! Test 2: the original works after the copy is cleared
BLOCK
  TYPE(UserFunction_) :: obj, copy
  REAL(DFP) :: val
  CALL SetLuaFunction(obj)
  CALL obj%Get(val=val, args=[1.0_DFP])
  copy = obj
  CALL copy%Get(val=val, args=[2.0_DFP])
  CALL copy%DEALLOCATE()
  CALL obj%Get(val=val, args=[4.0_DFP])
  CALL OK(ABS(val - 8.0_DFP) .LT. tol, "Copy: original keeps its state")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 3: a constant function replaces one with an open Lua state
BLOCK
  TYPE(UserFunction_) :: obj, const
  REAL(DFP) :: val
  CALL SetLuaFunction(obj)
  CALL obj%Get(val=val, args=[1.0_DFP])
  CALL const%Initiate(name="const", returnType=varopt%scalar, &
                      argType=varopt%constant)
  CALL const%SetScalarConstantVal(val=5.0_DFP)
  obj = const
  CALL const%DEALLOCATE()
  CALL obj%Get(val=val)
  CALL OK(ABS(val - 5.0_DFP) .LT. tol, "Copy: replace a Lua function")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 4: every element of an array copy has its own Lua state
BLOCK
  TYPE(UserFunction_) :: obj(2), copy(2)
  REAL(DFP) :: val(2)
  INTEGER(I4B) :: ii
  DO ii = 1, 2
    CALL SetLuaFunction(obj(ii))
    CALL obj(ii)%Get(val=val(ii), args=[1.0_DFP])
  END DO
  copy = obj
  DO ii = 1, 2
    CALL obj(ii)%DEALLOCATE()
  END DO
  DO ii = 1, 2
    CALL copy(ii)%Get(val=val(ii), args=[REAL(ii, DFP)])
    CALL copy(ii)%DEALLOCATE()
  END DO
  CALL OK(ALL(ABS(val - [2.0_DFP, 4.0_DFP]) .LT. tol), "Copy: array")
END BLOCK

CONTAINS

!> Set up a scalar function of one argument with a Lua script
SUBROUTINE SetLuaFunction(func)
  TYPE(UserFunction_), INTENT(INOUT) :: func
  CALL func%Initiate(name="luaFunc", returnType=varopt%scalar, &
                     argType=varopt%space, numArgs=1)
  CALL func%SetLuaScript(luaScript="./scalarfuncs.lua", &
                         luaFunctionName="Func1")
END SUBROUTINE SetLuaFunction

END PROGRAM main
