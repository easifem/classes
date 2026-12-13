!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: Query the metadata that Initiate stores

PROGRAM main
USE BaseType, ONLY: funcopt => TypeUserFunctionOpt
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: varopt => TypeFEVariableOpt
USE ExceptionHandler_Class, ONLY: e
USE Test_Method, ONLY: OK
USE UserFunction_Class, ONLY: UserFunction_
IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: a new object is not initiated
BLOCK
  TYPE(UserFunction_) :: obj
  CALL OK(.NOT. obj%IsInitiated(), "IsInitiated: false before Initiate")
END BLOCK

! Test 2: explicit counts are stored as given
BLOCK
  TYPE(UserFunction_) :: obj
  CALL obj%Initiate(name="f", returnType=varopt%vector, &
                    argType=varopt%spacetime, numArgs=3, numReturns=2)
  CALL OK(obj%IsInitiated(), "IsInitiated: true after Initiate")
  CALL OK(obj%GetArgType() .EQ. varopt%spacetime, "GetArgType: SpaceTime")
  CALL OK(obj%GetReturnType() .EQ. varopt%vector, "GetReturnType: Vector")
  CALL OK(obj%GetNumArgs() .EQ. 3, "GetNumArgs: explicit value")
  CALL OK(obj%GetNumReturns() .EQ. 2, "GetNumReturns: explicit value")
END BLOCK

! Test 3: omitted counts take the defaults of TypeUserFunctionOpt
BLOCK
  TYPE(UserFunction_) :: obj
  CALL obj%Initiate(name="f", returnType=varopt%scalar, &
                    argType=varopt%space)
  CALL OK(obj%GetNumArgs() .EQ. funcopt%spaceFuncArgs, &
          "GetNumArgs: Space default")
  CALL OK(obj%GetNumReturns() .EQ. funcopt%scalarFuncNumReturns, &
          "GetNumReturns: Scalar default")

  CALL obj%Initiate(name="f", returnType=varopt%vector, &
                    argType=varopt%time)
  CALL OK(obj%GetNumArgs() .EQ. funcopt%timeFuncArgs, &
          "GetNumArgs: Time default")
  CALL OK(obj%GetNumReturns() .EQ. funcopt%vectorFuncNumReturns, &
          "GetNumReturns: Vector default")

  CALL obj%Initiate(name="f", returnType=varopt%scalar, &
                    argType=varopt%constant)
  CALL OK(obj%GetNumArgs() .EQ. funcopt%constFuncArgs, &
          "GetNumArgs: Constant default")

  CALL obj%Initiate(name="f", returnType=varopt%scalar, &
                    argType=varopt%spacetime)
  CALL OK(obj%GetNumArgs() .EQ. funcopt%spaceTimeFuncArgs, &
          "GetNumArgs: SpaceTime default")
END BLOCK

! Test 4: a matrix function stores its shape
BLOCK
  TYPE(UserFunction_) :: obj
  CALL obj%Initiate(name="m", returnType=varopt%matrix, &
                    argType=varopt%constant, numReturns=6, &
                    returnShape=[2, 3])
  CALL OK(obj%GetReturnType() .EQ. varopt%matrix, "GetReturnType: Matrix")
  CALL OK(ALL(obj%GetReturnShape() .EQ. [2, 3]), "GetReturnShape: (2, 3)")
  CALL OK(obj%GetNumReturns() .EQ. 6, "GetNumReturns: 2 times 3")
END BLOCK

! Test 5: a scalar function leaves returnShape at zero
BLOCK
  TYPE(UserFunction_) :: obj
  CALL obj%Initiate(name="s", returnType=varopt%scalar, &
                    argType=varopt%constant)
  CALL OK(ALL(obj%GetReturnShape() .EQ. 0), "GetReturnShape: scalar")
END BLOCK

! Test 6: a second Initiate replaces the earlier metadata
BLOCK
  TYPE(UserFunction_) :: obj
  CALL obj%Initiate(name="m", returnType=varopt%matrix, &
                    argType=varopt%constant, numReturns=4, &
                    returnShape=[2, 2])
  CALL obj%Initiate(name="s", returnType=varopt%scalar, &
                    argType=varopt%time)
  CALL OK(obj%GetReturnType() .EQ. varopt%scalar, &
          "Initiate: returnType replaced")
  CALL OK(obj%GetArgType() .EQ. varopt%time, "Initiate: argType replaced")
  CALL OK(ALL(obj%GetReturnShape() .EQ. 0), "Initiate: shape reset")
END BLOCK

END PROGRAM main
