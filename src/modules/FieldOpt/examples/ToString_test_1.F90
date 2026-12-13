!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Convert a field type code to its name with ToString
!
! ToString returns the name of a field type code: NORMAL, CONSTANT,
! SPACE, TIME or SPACETIME. FIELD_TYPE_CONSTANT_SPACE has the same
! code as FIELD_TYPE_TIME, so its name is TIME. In the same way the
! name of FIELD_TYPE_CONSTANT_TIME is SPACE.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FieldOpt_Class, ONLY: FIELD_TYPE_CONSTANT
USE FieldOpt_Class, ONLY: FIELD_TYPE_CONSTANT_SPACE
USE FieldOpt_Class, ONLY: FIELD_TYPE_CONSTANT_TIME
USE FieldOpt_Class, ONLY: FIELD_TYPE_NORMAL
USE FieldOpt_Class, ONLY: FIELD_TYPE_SPACE
USE FieldOpt_Class, ONLY: FIELD_TYPE_SPACETIME
USE FieldOpt_Class, ONLY: FIELD_TYPE_TIME
USE FieldOpt_Class, ONLY: TypeFieldOpt
USE Test_Method, ONLY: OK
IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: names of the five field types
BLOCK
  CALL OK(TypeFieldOpt%ToString(FIELD_TYPE_NORMAL) .EQ. "NORMAL", &
          "ToString: NORMAL")
  CALL OK(TypeFieldOpt%ToString(FIELD_TYPE_CONSTANT) .EQ. "CONSTANT", &
          "ToString: CONSTANT")
  CALL OK(TypeFieldOpt%ToString(FIELD_TYPE_SPACE) .EQ. "SPACE", &
          "ToString: SPACE")
  CALL OK(TypeFieldOpt%ToString(FIELD_TYPE_TIME) .EQ. "TIME", &
          "ToString: TIME")
  CALL OK(TypeFieldOpt%ToString(FIELD_TYPE_SPACETIME) .EQ. "SPACETIME", &
          "ToString: SPACETIME")
END BLOCK

! Test 2: the result has no trailing blanks
BLOCK
  CALL OK(LEN(TypeFieldOpt%ToString(FIELD_TYPE_TIME)) .EQ. 4, &
          "ToString: length of TIME is 4")
END BLOCK

! Test 3: the components of TypeFieldOpt give the same names
BLOCK
  CALL OK(TypeFieldOpt%ToString(TypeFieldOpt%constant) .EQ. "CONSTANT", &
          "ToString: TypeFieldOpt%constant")
  CALL OK(TypeFieldOpt%ToString(TypeFieldOpt%spaceTime) .EQ. &
          "SPACETIME", "ToString: TypeFieldOpt%spaceTime")
END BLOCK

! Test 4: CONSTANT_SPACE and CONSTANT_TIME are aliases of TIME, SPACE
BLOCK
  CALL OK(TypeFieldOpt%ToString(FIELD_TYPE_CONSTANT_SPACE) .EQ. "TIME", &
          "ToString: CONSTANT_SPACE gives TIME")
  CALL OK(TypeFieldOpt%ToString(FIELD_TYPE_CONSTANT_TIME) .EQ. "SPACE", &
          "ToString: CONSTANT_TIME gives SPACE")
END BLOCK

END PROGRAM main
