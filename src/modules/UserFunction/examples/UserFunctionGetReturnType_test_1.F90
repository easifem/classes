!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: Convert return-type names to their integer codes

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: varopt => TypeFEVariableOpt
USE ExceptionHandler_Class, ONLY: e
USE Test_Method, ONLY: OK
USE UserFunction_Class, ONLY: UserFunctionGetReturnType
IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: full names give the Scalar, Vector and Matrix codes
BLOCK
  CALL OK(UserFunctionGetReturnType("Scalar") .EQ. varopt%scalar, &
          "UserFunctionGetReturnType: Scalar")
  CALL OK(UserFunctionGetReturnType("Vector") .EQ. varopt%vector, &
          "UserFunctionGetReturnType: Vector")
  CALL OK(UserFunctionGetReturnType("Matrix") .EQ. varopt%matrix, &
          "UserFunctionGetReturnType: Matrix")
END BLOCK

! Test 2: only the first character counts, case is ignored
BLOCK
  CALL OK(UserFunctionGetReturnType("s") .EQ. varopt%scalar, &
          "UserFunctionGetReturnType: lower-case initial")
  CALL OK(UserFunctionGetReturnType("Vec") .EQ. varopt%vector, &
          "UserFunctionGetReturnType: short name")
  CALL OK(UserFunctionGetReturnType("MATRIX") .EQ. varopt%matrix, &
          "UserFunctionGetReturnType: upper-case name")
END BLOCK

! Test 3: an unknown initial gives -1
BLOCK
  CALL OK(UserFunctionGetReturnType("Tensor") .EQ. -1, &
          "UserFunctionGetReturnType: unknown name")
END BLOCK

END PROGRAM main
