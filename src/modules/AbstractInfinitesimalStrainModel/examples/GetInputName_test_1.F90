!> author: Shion Shimizu
! date: 2026-11-24
! summary: Name of an input
!
! The default name of an input is the name of its parameter.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ElasticTestModel_Class, ONLY: ElasticTestModel_
USE ExceptionHandler_Class, ONLY: e
USE Test_Method, ONLY: OK

IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: the names of the parameters, and an empty name out of range
BLOCK
  TYPE(ElasticTestModel_) :: obj

  CALL OK(obj%GetInputName(1) .EQ. "bulkModulus" .AND. &
          obj%GetInputName(2) .EQ. "shearModulus", &
          "GetInputName: names of the parameters")
  CALL OK(obj%GetInputName(0) .EQ. "" .AND. obj%GetInputName(3) .EQ. "", &
          "GetInputName: out of range")
END BLOCK

! Test 2: the input of the third parameter
BLOCK
  TYPE(ElasticTestModel_) :: obj

  CALL obj%ImportFromToml(tomlName="extra", filename="./toml/model.toml")
  CALL OK(obj%GetInputName(3) .EQ. "extra", "GetInputName: extra")
END BLOCK
END PROGRAM main
