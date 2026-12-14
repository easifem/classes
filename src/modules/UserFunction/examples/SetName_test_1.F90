!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: Set and get the name of a user function

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: varopt => TypeFEVariableOpt
USE ExceptionHandler_Class, ONLY: e
USE Test_Method, ONLY: OK
USE UserFunction_Class, ONLY: UserFunction_
IMPLICIT NONE

TYPE(UserFunction_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: Initiate stores the name, GetName returns it trimmed
BLOCK
  CALL obj%Initiate(name="load", returnType=varopt%scalar, &
                    argType=varopt%constant)
  CALL OK(obj%GetName() .EQ. "load", "GetName: name from Initiate")
  CALL OK(LEN(obj%GetName()) .EQ. 4, "GetName: no trailing blanks")
END BLOCK

! Test 2: SetName replaces the name and keeps the metadata
BLOCK
  CALL obj%SetName("pressure")
  CALL OK(obj%GetName() .EQ. "pressure", "SetName: new name")
  CALL OK(obj%IsInitiated(), "SetName: object stays initiated")
  CALL OK(obj%GetReturnType() .EQ. varopt%scalar, &
          "SetName: returnType unchanged")
END BLOCK

! Test 3: SetName works on an object that is not initiated
BLOCK
  TYPE(UserFunction_) :: obj2
  CALL obj2%SetName("f")
  CALL OK(obj2%GetName() .EQ. "f", "SetName: before Initiate")
  CALL OK(.NOT. obj2%IsInitiated(), "SetName: does not initiate")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
