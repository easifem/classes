!> author: Shion Shimizu
! date: 2026-11-25
! summary: Import the options of the model
!
! The key elasticity selects the elastic model. An unknown name is a
! configuration error in a Debug build; in a Release build it leaves the
! model without an elastic model, and ValidateModel reports it.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE PlasticTestModel_Class, ONLY: PlasticTestModel_
USE Test_Method, ONLY: OK

IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: default elasticity
BLOCK
  TYPE(PlasticTestModel_) :: obj

  CALL obj%ImportFromToml(tomlName="sy", filename="./toml/model.toml")
  CALL OK(obj%GetElasticPropsSize() .EQ. 2, &
          "ImportOptionFromToml: isotropic by default")
  CALL OK(obj%GetInputPropName(1) .EQ. "E" .AND. &
          obj%GetInputPropName(6) .EQ. "sy", &
          "ImportOptionFromToml: input names after the options")
END BLOCK
END PROGRAM main
