!> author: Shion Shimizu
! date: 2026-11-24
! summary: Name of the property of the material for an input
!
! It is empty for an input that is not given, and out of range.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ElasticTestModel_Class, ONLY: ElasticTestModel_
USE ExceptionHandler_Class, ONLY: e
USE Test_Method, ONLY: OK

IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: nothing is set
BLOCK
  TYPE(ElasticTestModel_) :: obj

  CALL OK(obj%GetInputPropName(1) .EQ. "", "GetInputPropName: not set")
END BLOCK

! Test 2: one name is set
BLOCK
  TYPE(ElasticTestModel_) :: obj

  CALL obj%SetInputPropName(indx=2, name="nu")
  CALL OK(obj%GetInputPropName(2) .EQ. "nu", "GetInputPropName: name")
  CALL OK(obj%GetInputPropName(1) .EQ. "" .AND. &
          obj%GetInputPropName(9) .EQ. "", &
          "GetInputPropName: not given and out of range")
END BLOCK
END PROGRAM main
