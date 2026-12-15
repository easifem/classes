!> author: Shion Shimizu
! date: 2026-11-24
! summary: Set the name of the property of the material for an input
!
! An empty name marks the input as not given.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ElasticTestModel_Class, ONLY: ElasticTestModel_
USE ExceptionHandler_Class, ONLY: e
USE Test_Method, ONLY: OK

IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: set a name, then mark the input as not given
BLOCK
  TYPE(ElasticTestModel_) :: obj

  CALL obj%SetInputPropName(indx=1, name="E")
  CALL OK(obj%GetInputPropName(1) .EQ. "E", "SetInputPropName: name")

  CALL obj%SetInputPropName(indx=1, name="")
  CALL OK(obj%GetInputPropName(1) .EQ. "", "SetInputPropName: not given")
END BLOCK
END PROGRAM main
