!> author: Shion Shimizu
! date: 2026-11-25
! summary: Import the options of the model itself
!
! The test model reads hardening; the default reads nothing.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE PlasticTestModel_Class, ONLY: PlasticTestModel_
USE Test_Method, ONLY: OK

IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: the option hardening
BLOCK
  TYPE(PlasticTestModel_) :: obj

  CALL obj%ImportFromToml(tomlName="hardening", filename="./toml/model.toml")
  CALL OK(obj%GetTotalProps() .EQ. 4 .AND. &
          obj%GetPropName(4) .EQ. "hardeningModulus" .AND. &
          obj%GetInputPropName(7) .EQ. "H", &
          "ImportOwnOptionFromToml: hardening")
END BLOCK
END PROGRAM main
