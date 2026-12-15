!> author: Shion Shimizu
! date: 2026-11-23
! summary: Import the model from its toml table
!
! The table gives the name, the options, and the name of a property of
! the material for each input. It holds no value.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ElasticTestModel_Class, ONLY: ElasticTestModel_
USE ExceptionHandler_Class, ONLY: e
USE Test_Method, ONLY: OK

IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: the name and the properties of two inputs
BLOCK
  TYPE(ElasticTestModel_) :: obj

  CALL obj%ImportFromToml(tomlName="kg", filename="./toml/model.toml")

  CALL OK(obj%GetName() .EQ. "elasticTest", "ImportFromToml: name")
  CALL OK(obj%GetInputPropName(1) .EQ. "K" .AND. &
          obj%GetInputPropName(2) .EQ. "G", &
          "ImportFromToml: properties of K and G")
  CALL OK(obj%GetInputPropName(3) .EQ. "", &
          "ImportFromToml: out of range")
END BLOCK

! Test 2: the options come first, so the input of the option is read
BLOCK
  TYPE(ElasticTestModel_) :: obj

  CALL obj%ImportFromToml(tomlName="extra", filename="./toml/model.toml")

  CALL OK(obj%GetInputPropName(1) .EQ. "K" .AND. &
          obj%GetInputPropName(2) .EQ. "G" .AND. &
          obj%GetInputPropName(3) .EQ. "x", &
          "ImportFromToml: properties of K, G and extra")
END BLOCK
END PROGRAM main
