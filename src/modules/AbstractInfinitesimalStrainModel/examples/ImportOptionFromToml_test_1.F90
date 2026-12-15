!> author: Shion Shimizu
! date: 2026-11-24
! summary: Import the options of the model
!
! The test model reads the option `extraParameter`. It adds a third
! parameter.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ElasticTestModel_Class, ONLY: ElasticTestModel_
USE ExceptionHandler_Class, ONLY: e
USE Test_Method, ONLY: OK

IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: without the option the model has the elastic block only
BLOCK
  TYPE(ElasticTestModel_) :: obj

  CALL obj%ImportFromToml(tomlName="kg", filename="./toml/model.toml")
  CALL OK(obj%GetTotalProps() .EQ. 2, "ImportOptionFromToml: default")
END BLOCK

! Test 2: the option adds a parameter and its input
BLOCK
  TYPE(ElasticTestModel_) :: obj

  CALL obj%ImportFromToml(tomlName="extra", filename="./toml/model.toml")
  CALL OK(obj%GetTotalProps() .EQ. 3 .AND. obj%GetPropName(3) .EQ. "extra", &
          "ImportOptionFromToml: extraParameter")
END BLOCK
END PROGRAM main
