!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing IsInitiated method of LinSolverOpt class

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE LinSolverOpt_Class, ONLY: LinSolverOpt_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(LinSolverOpt_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: a new object is not initiated
BLOCK
  CALL OK(.NOT. obj%IsInitiated(), "IsInitiated new object")
END BLOCK

! Test 2: true after Initiate
BLOCK
  CALL obj%Initiate(engine="NATIVE_SERIAL")
  CALL OK(obj%IsInitiated(), "IsInitiated after Initiate")
END BLOCK

! Test 3: false after Deallocate
BLOCK
  CALL obj%DEALLOCATE()
  CALL OK(.NOT. obj%IsInitiated(), "IsInitiated after Deallocate")
END BLOCK

END PROGRAM main
