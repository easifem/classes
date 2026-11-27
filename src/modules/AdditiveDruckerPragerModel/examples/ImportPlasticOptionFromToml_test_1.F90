!> author: Shion Shimizu
! date: 2026-11-27
! summary: Import mohrCoulombMatch
!
! The default `outerCone` gives the angles as plastic parameters. `none` gives
! `eta`, `etaBar` and `xi`.

PROGRAM main
USE AdditiveDruckerPragerModel_Class, ONLY: AdditiveDruckerPragerModel_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE Test_Method, ONLY: OK

IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: the default, outerCone
BLOCK
  TYPE(AdditiveDruckerPragerModel_) :: obj

  CALL obj%ImportFromToml(tomlName="outer", filename="./toml/model.toml")
  CALL OK(obj%GetTotalProps() .EQ. 6 .AND. &
          obj%GetPropName(5) .EQ. "frictionAngle" .AND. &
          obj%GetInputPropName(8) .EQ. "phi", &
          "ImportPlasticOptionFromToml: outerCone")
END BLOCK

! Test 2: none
BLOCK
  TYPE(AdditiveDruckerPragerModel_) :: obj

  CALL obj%ImportFromToml(tomlName="none", filename="./toml/model.toml")
  CALL OK(obj%GetTotalProps() .EQ. 7 .AND. &
          obj%GetPropName(5) .EQ. "eta" .AND. &
          obj%GetPropName(7) .EQ. "xi" .AND. &
          obj%GetInputPropName(10) .EQ. "xi", &
          "ImportPlasticOptionFromToml: none")
END BLOCK
END PROGRAM main
