! This program is a part of EASIFEM library
! Copyright (C) 2020-2021  Vikas Sharma, Ph.D
!
! This program is free software: you can redistribute it and/or modify
! it under the terms of the GNU General Public License as published by
! the Free Software Foundation, either version 3 of the License, or
! (at your option) any later version.
!
! This program is distributed in the hope that it will be useful,
! but WITHOUT ANY WARRANTY; without even the implied warranty of
! MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
! GNU General Public License for more details.
!
! You should have received a copy of the GNU General Public License
! along with this program.  If not, see <https: //www.gnu.org/licenses/>
!

SUBMODULE(UserFunction_Class) ConstructorMethods
USE StringUtility, ONLY: UpperCase
#ifdef USE_LUA
USE LuaInterface, ONLY: lua_close
#endif
USE BaseType, ONLY: varopt => TypeFEVariableOpt
USE GlobalData, ONLY: CHAR_LF
USE Display_Method, ONLY: Display
USE Display_Method, ONLY: ToString
IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = &
  "UserFunction_Class@ConstructorMethods.F90"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                  UserFunctionGetReturnType
!----------------------------------------------------------------------------

MODULE PROCEDURE UserFunctionGetReturnType
  CHARACTER(1) :: name0
  name0 = UpperCase(NAME(1:1))

  SELECT CASE (name0)
  CASE ("S")
    ans = varopt%Scalar
  CASE ("V")
    ans = varopt%Vector
  CASE ("M")
    ans = varopt%Matrix
  CASE DEFAULT
    ans = -1
  END SELECT
END PROCEDURE UserFunctionGetReturnType

!----------------------------------------------------------------------------
!                                                      UserFunctionGetArgType
!----------------------------------------------------------------------------

MODULE PROCEDURE UserFunctionGetArgType
  CHARACTER(2) :: name0
  INTEGER(I4B) :: n

  name0 = UpperCase(NAME(1:2))

  SELECT CASE (name0)
  CASE ("CO")
    ans = varopt%Constant
  CASE ("TI")
    ans = varopt%Time
  CASE ("OT", "SO")
    ans = varopt%SolutionDependent
  CASE ("SP")
    n = LEN_TRIM(NAME)
    IF (n > 5) THEN
      ans = varopt%SpaceTime
    ELSE
      ans = varopt%Space
    END IF
  CASE DEFAULT
    ans = -1
  END SELECT
END PROCEDURE UserFunctionGetArgType

!----------------------------------------------------------------------------
!                                                         GetDefaultNumArgs
!----------------------------------------------------------------------------

FUNCTION GetDefaultNumArgs(argType) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: argType
  INTEGER(I4B) :: ans

  SELECT CASE (argType)
  CASE (varopt%Constant)
    ans = funcopt%constFuncArgs
  CASE (varopt%Space)
    ans = funcopt%spaceFuncArgs
  CASE (varopt%Time)
    ans = funcopt%timeFuncArgs
  CASE (varopt%SpaceTime)
    ans = funcopt%spaceTimeFuncArgs
  CASE DEFAULT
    ans = -1
  END SELECT

END FUNCTION GetDefaultNumArgs

!----------------------------------------------------------------------------
!                                                     GetDefaultNumReturns
!----------------------------------------------------------------------------

FUNCTION GetDefaultNumReturns(returnType) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: returnType
  INTEGER(I4B) :: ans

  SELECT CASE (returnType)
  CASE (varopt%Scalar)
    ans = funcopt%scalarFuncNumReturns
  CASE (varopt%Vector)
    ans = funcopt%vectorFuncNumReturns
  CASE (varopt%Matrix)
    ans = funcopt%matrixFuncNumReturns
  CASE DEFAULT
    ans = -1
  END SELECT
END FUNCTION GetDefaultNumReturns

!----------------------------------------------------------------------------
!                                                             Deallocate
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Deallocate
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_Deallocate()"
#endif

  LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[START] ')
#endif

#ifdef USE_LUA
  IF (obj%isLuaStateOpen) CALL lua_close(obj%luaState)
#endif
  obj%luaState = C_NULL_PTR
  obj%isLuaStateOpen = math%no

  obj%isInit = math%no
  obj%isExternalFunc = math%no
  obj%isLuaScript = math%no
  obj%luaScript = ""
  obj%luaFunctionName = ""
  obj%engineID = math%zero_i
  obj%returnType = math%zero_i
  obj%returnShape = math%zero_i
  obj%argType = math%zero_i
  obj%numArgs = math%zero_i
  obj%numReturns = math%zero_i
  obj%scalarValue = math%zero
  obj%name = ""
  obj%vectorValue = math%zero
  obj%matrixValue = math%zero
  obj%scalarFunction => NULL()
  obj%vectorFunction => NULL()
  obj%matrixFunction => NULL()
  CALL obj%scalarEqParser%DEALLOCATE()

  isok = ALLOCATED(obj%vectorEqParser)
  IF (isok) DEALLOCATE (obj%vectorEqParser)

  isok = ALLOCATED(obj%matrixEqParser)
  IF (isok) DEALLOCATE (obj%matrixEqParser)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[END] ')
#endif
END PROCEDURE obj_Deallocate

!----------------------------------------------------------------------------
!                                                             Deallocate
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Final
  CALL obj%DEALLOCATE()
END PROCEDURE obj_Final

!----------------------------------------------------------------------------
!                                                                       Copy
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Copy
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_Copy()"
#endif

  TYPE(EquationParser_) :: scalarEqParser
  TYPE(EquationParser_), ALLOCATABLE :: vectorEqParser(:)
  TYPE(EquationParser_), ALLOCATABLE :: matrixEqParser(:, :)
  INTEGER(I4B) :: nrow, ncol
  LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[START] ')
#endif

  ! The copy never shares the Lua state of obj2.
  ! It opens its own state at the first evaluation.
#ifdef USE_LUA
  IF (obj%isLuaStateOpen) CALL lua_close(obj%luaState)
#endif
  obj%luaState = C_NULL_PTR
  obj%isLuaStateOpen = math%no

  ! Copy the parsers of obj2 before the parsers of obj are freed
  scalarEqParser = obj2%scalarEqParser

  isok = ALLOCATED(obj2%vectorEqParser)
  IF (isok) THEN
    nrow = SIZE(obj2%vectorEqParser)
    ALLOCATE (vectorEqParser(nrow))
    vectorEqParser = obj2%vectorEqParser
  END IF

  isok = ALLOCATED(obj2%matrixEqParser)
  IF (isok) THEN
    nrow = SIZE(obj2%matrixEqParser, 1)
    ncol = SIZE(obj2%matrixEqParser, 2)
    ALLOCATE (matrixEqParser(nrow, ncol))
    matrixEqParser = obj2%matrixEqParser
  END IF

  obj%isInit = obj2%isInit
  obj%isExternalFunc = obj2%isExternalFunc
  obj%isLuaScript = obj2%isLuaScript
  obj%luaScript = obj2%luaScript
  obj%luaFunctionName = obj2%luaFunctionName
  obj%engineID = obj2%engineID
  obj%returnType = obj2%returnType
  obj%returnShape = obj2%returnShape
  obj%argType = obj2%argType
  obj%numArgs = obj2%numArgs
  obj%numReturns = obj2%numReturns
  obj%scalarValue = obj2%scalarValue
  obj%name = obj2%name
  obj%vectorValue = obj2%vectorValue
  obj%matrixValue = obj2%matrixValue
  obj%scalarFunction => obj2%scalarFunction
  obj%vectorFunction => obj2%vectorFunction
  obj%matrixFunction => obj2%matrixFunction

  ! MOVE_ALLOC also frees the old parsers of obj if obj2 has none
  obj%scalarEqParser = scalarEqParser
  CALL MOVE_ALLOC(from=vectorEqParser, to=obj%vectorEqParser)
  CALL MOVE_ALLOC(from=matrixEqParser, to=obj%matrixEqParser)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[END] ')
#endif
END PROCEDURE obj_Copy

!----------------------------------------------------------------------------
!                                                                    Initiate
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Initiate
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_Initiate()"
  INTEGER(I4B) :: tsize
#endif

  LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[START] ')
#endif

  CALL obj%DEALLOCATE()
  obj%isInit = math%yes

  obj%name = NAME
  obj%returnType = returnType
  obj%argType = argType

! Handle optional arguments numArgs
  isok = PRESENT(numArgs)
  IF (isok) THEN
    obj%numArgs = numArgs
  ELSE
    obj%numArgs = GetDefaultNumArgs(argType)
  END IF

! Handle optional arguments numReturns
! obj%numReturns = numReturns
  isok = PRESENT(numReturns)
  IF (isok) THEN
    obj%numReturns = numReturns
  ELSE
    obj%numReturns = GetDefaultNumReturns(returnType)
  END IF

! obj%returnShape = returnShape
#ifdef DEBUG_VER
  isok = obj%returnType == varopt%matrix
  IF (isok) THEN
    isok = PRESENT(returnShape)
    CALL AssertError1(isok, myName, &
                      'When returnType is Matrix, &
    &then returnShape should be present.')

    tsize = returnShape(1) * returnShape(2)
    CALL AssertError2(tsize, obj%numReturns, myName, &
                      'a=returnShaoe(1)*returnShape(2), b=obj%numReturns')

    CALL AssertError3(returnShape(1), funcopt%maxMatrixValue, myName, &
                      'a=returnShape(1), b=funcopt%maxMatrixValue')

    CALL AssertError3(returnShape(2), funcopt%maxMatrixValue, myName, &
                      'a=returnShape(2), b=funcopt%maxMatrixValue')
  END IF
#endif

#ifdef DEBUG_VER
  isok = obj%returnType == varopt%vector
  IF (isok) THEN
    CALL AssertError3(obj%numReturns, funcopt%maxVectorValue, myName, &
                      'a=obj%numReturns, b=funcopt%maxVectorValue')
  END IF
#endif

#ifdef DEBUG_VER
  isok = obj%returnType == varopt%scalar
  IF (isok) THEN
    CALL AssertError2(obj%numReturns, math%one_i, myName, &
                      'a=obj%numReturns, b=1')
  END IF
#endif

  isok = PRESENT(returnShape)
  IF (isok) obj%returnShape = returnShape

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[END] ')
#endif
END PROCEDURE obj_Initiate

!----------------------------------------------------------------------------
!                                                             Deallocate
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Deallocate_Vector
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_Deallocate_Vector()"
#endif
#include "../../include/deallocate_vector.F90"
END PROCEDURE obj_Deallocate_Vector

!----------------------------------------------------------------------------
!                                                             Deallocate
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Deallocate_Ptr_Vector
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_Deallocate_Ptr_Vector()"
#endif
#include "../../include/deallocate_vector_ptr.F90"
END PROCEDURE obj_Deallocate_Ptr_Vector

!----------------------------------------------------------------------------
!                                                              Include Error
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE ConstructorMethods
