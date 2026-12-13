!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: Convert argument-kind names to their integer codes

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: varopt => TypeFEVariableOpt
USE ExceptionHandler_Class, ONLY: e
USE Test_Method, ONLY: OK
USE UserFunction_Class, ONLY: UserFunctionGetArgType
IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: full names give their codes
BLOCK
  CALL OK(UserFunctionGetArgType("Constant") .EQ. varopt%constant, &
          "UserFunctionGetArgType: Constant")
  CALL OK(UserFunctionGetArgType("Space") .EQ. varopt%space, &
          "UserFunctionGetArgType: Space")
  CALL OK(UserFunctionGetArgType("Time") .EQ. varopt%time, &
          "UserFunctionGetArgType: Time")
  CALL OK(UserFunctionGetArgType("SpaceTime") .EQ. varopt%spacetime, &
          "UserFunctionGetArgType: SpaceTime")
  CALL OK(UserFunctionGetArgType("SolutionDependent") .EQ. &
          varopt%solutionDependent, &
          "UserFunctionGetArgType: SolutionDependent")
END BLOCK

! Test 2: case is ignored, OT also selects SolutionDependent
BLOCK
  CALL OK(UserFunctionGetArgType("constant") .EQ. varopt%constant, &
          "UserFunctionGetArgType: lower-case name")
  CALL OK(UserFunctionGetArgType("SPACETIME") .EQ. varopt%spacetime, &
          "UserFunctionGetArgType: upper-case name")
  CALL OK(UserFunctionGetArgType("Other") .EQ. varopt%solutionDependent, &
          "UserFunctionGetArgType: OT prefix")
END BLOCK

! Test 3: a SP name longer than five characters is SpaceTime
BLOCK
  CALL OK(UserFunctionGetArgType("Space ") .EQ. varopt%space, &
          "UserFunctionGetArgType: trailing blank ignored")
  CALL OK(UserFunctionGetArgType("Spaces") .EQ. varopt%spacetime, &
          "UserFunctionGetArgType: six letters give SpaceTime")
END BLOCK

! Test 4: an unknown prefix gives -1
BLOCK
  CALL OK(UserFunctionGetArgType("Random") .EQ. -1, &
          "UserFunctionGetArgType: unknown name")
END BLOCK

END PROGRAM main
