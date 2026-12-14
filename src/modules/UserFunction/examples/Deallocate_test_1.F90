!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: Clear a user function, an array and a pointer-wrapper array

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: varopt => TypeFEVariableOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE Test_Method, ONLY: OK
USE UserFunction_Class, ONLY: UserFunction_
USE UserFunction_Class, ONLY: UserFunctionDeallocate
USE UserFunction_Class, ONLY: UserFunctionPointer_
IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: DEALLOCATE clears the metadata of one object
BLOCK
  TYPE(UserFunction_) :: obj
  CALL obj%Initiate(name="f", returnType=varopt%vector, &
                    argType=varopt%space, numArgs=2, numReturns=2)
  CALL obj%SetVectorConstantVal([1.0_DFP, 2.0_DFP])
  CALL obj%DEALLOCATE()
  CALL OK(.NOT. obj%IsInitiated(), "Deallocate: isInit is false")
  CALL OK(obj%GetName() .EQ. "", "Deallocate: name is empty")
  CALL OK(obj%GetNumArgs() .EQ. 0, "Deallocate: numArgs is zero")
  CALL OK(obj%GetNumReturns() .EQ. 0, "Deallocate: numReturns is zero")
  CALL OK(obj%GetReturnType() .EQ. 0, "Deallocate: returnType is zero")
  CALL OK(obj%GetArgType() .EQ. 0, "Deallocate: argType is zero")
  CALL OK(ALL(obj%GetReturnShape() .EQ. 0), &
          "Deallocate: returnShape is zero")
END BLOCK

! Test 2: the generic UserFunctionDeallocate clears one object
BLOCK
  TYPE(UserFunction_) :: obj
  CALL obj%Initiate(name="f", returnType=varopt%scalar, &
                    argType=varopt%constant)
  CALL UserFunctionDeallocate(obj)
  CALL OK(.NOT. obj%IsInitiated(), "UserFunctionDeallocate: scalar obj")
END BLOCK

! Test 3: an allocatable array is released
BLOCK
  CLASS(UserFunction_), ALLOCATABLE :: obj(:)
  ALLOCATE (obj(2))
  CALL obj(1)%Initiate(name="f1", returnType=varopt%scalar, &
                       argType=varopt%constant)
  CALL obj(2)%Initiate(name="f2", returnType=varopt%scalar, &
                       argType=varopt%constant)
  CALL UserFunctionDeallocate(obj)
  CALL OK(.NOT. ALLOCATED(obj), "UserFunctionDeallocate: array released")
END BLOCK

! Test 4: an unallocated array stays unallocated
BLOCK
  CLASS(UserFunction_), ALLOCATABLE :: obj(:)
  CALL UserFunctionDeallocate(obj)
  CALL OK(.NOT. ALLOCATED(obj), "UserFunctionDeallocate: empty array")
END BLOCK

! Test 5: pointer wrappers are released, the targets are only cleared
BLOCK
  TYPE(UserFunction_), TARGET :: f1, f2
  TYPE(UserFunctionPointer_), ALLOCATABLE :: obj(:)
  CALL f1%Initiate(name="f1", returnType=varopt%scalar, &
                   argType=varopt%constant)
  CALL f2%Initiate(name="f2", returnType=varopt%scalar, &
                   argType=varopt%constant)
  ALLOCATE (obj(3))
  obj(1)%ptr => f1
  obj(2)%ptr => f2
  CALL UserFunctionDeallocate(obj)
  CALL OK(.NOT. ALLOCATED(obj), "UserFunctionDeallocate: wrappers released")
  CALL OK(.NOT. f1%IsInitiated(), "UserFunctionDeallocate: f1 cleared")
  CALL OK(.NOT. f2%IsInitiated(), "UserFunctionDeallocate: f2 cleared")
END BLOCK

END PROGRAM main
