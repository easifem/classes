!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Convert a field type name to its code with ToNumber
!
! ToNumber returns the code of a field type name. The name is not
! case sensitive. CONSTANTSPACE gives the code of TIME, and
! CONSTANTTIME gives the code of SPACE. ToString of the code gives
! back the name, except for these two aliases.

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

! Test 1: codes of the five field types
BLOCK
  CALL OK(TypeFieldOpt%ToNumber("NORMAL") .EQ. FIELD_TYPE_NORMAL, &
          "ToNumber: NORMAL")
  CALL OK(TypeFieldOpt%ToNumber("CONSTANT") .EQ. FIELD_TYPE_CONSTANT, &
          "ToNumber: CONSTANT")
  CALL OK(TypeFieldOpt%ToNumber("SPACE") .EQ. FIELD_TYPE_SPACE, &
          "ToNumber: SPACE")
  CALL OK(TypeFieldOpt%ToNumber("TIME") .EQ. FIELD_TYPE_TIME, &
          "ToNumber: TIME")
  CALL OK(TypeFieldOpt%ToNumber("SPACETIME") .EQ. FIELD_TYPE_SPACETIME, &
          "ToNumber: SPACETIME")
END BLOCK

! Test 2: the name is not case sensitive
BLOCK
  CALL OK(TypeFieldOpt%ToNumber("space") .EQ. FIELD_TYPE_SPACE, &
          "ToNumber: lower case")
  CALL OK(TypeFieldOpt%ToNumber("SpaceTime") .EQ. FIELD_TYPE_SPACETIME, &
          "ToNumber: mixed case")
END BLOCK

! Test 3: trailing blanks are ignored
BLOCK
  CALL OK(TypeFieldOpt%ToNumber("TIME   ") .EQ. FIELD_TYPE_TIME, &
          "ToNumber: trailing blanks")
END BLOCK

! Test 4: the aliases CONSTANTSPACE and CONSTANTTIME
BLOCK
  CALL OK(TypeFieldOpt%ToNumber("CONSTANTSPACE") .EQ. &
          FIELD_TYPE_CONSTANT_SPACE, "ToNumber: CONSTANTSPACE")
  CALL OK(TypeFieldOpt%ToNumber("CONSTANTSPACE") .EQ. FIELD_TYPE_TIME, &
          "ToNumber: CONSTANTSPACE is TIME")
  CALL OK(TypeFieldOpt%ToNumber("CONSTANTTIME") .EQ. &
          FIELD_TYPE_CONSTANT_TIME, "ToNumber: CONSTANTTIME")
  CALL OK(TypeFieldOpt%ToNumber("CONSTANTTIME") .EQ. FIELD_TYPE_SPACE, &
          "ToNumber: CONSTANTTIME is SPACE")
END BLOCK

! Test 5: ToString(ToNumber(name)) gives back the name
BLOCK
  CALL OK(TypeFieldOpt%ToString(TypeFieldOpt%ToNumber("spacetime")) &
          .EQ. "SPACETIME", "ToNumber: round trip")
END BLOCK

END PROGRAM main
