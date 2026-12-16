!> author: Shion Shimizu
! date: 2026-11-27
! summary: Check the model before use
!
! The check of the parent passes. Then the model must know the value of
! `mohrCoulombMatch`.

PROGRAM main
USE AdditiveDruckerPragerModel_Class, ONLY: AdditiveDruckerPragerModel_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK

IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: a known and an unknown match
BLOCK
  TYPE(AdditiveDruckerPragerModel_) :: obj
  LOGICAL(LGT) :: isok
  CHARACTER(:), ALLOCATABLE :: msg

  CALL obj%ImportFromToml(tomlName="outer", filename="./toml/model.toml")
  CALL obj%ValidateModel(isok=isok, msg=msg)
  CALL OK(isok .AND. LEN(msg) .EQ. 0, "ValidateModel: outerCone")

  CALL obj%ImportFromToml(tomlName="unknown", filename="./toml/model.toml")
  CALL obj%ValidateModel(isok=isok, msg=msg)
  CALL OK(.NOT. isok .AND. INDEX(msg, "mohrCoulombMatch") .GT. 0, &
          "ValidateModel: unknown match")
END BLOCK

! Test 2: the parent fails first without an elastic model
BLOCK
  TYPE(AdditiveDruckerPragerModel_) :: obj
  LOGICAL(LGT) :: isok
  CHARACTER(:), ALLOCATABLE :: msg

  CALL obj%ValidateModel(isok=isok, msg=msg)
  CALL OK(.NOT. isok .AND. INDEX(msg, "mohrCoulombMatch") .EQ. 0, &
          "ValidateModel: no elastic model")
END BLOCK
END PROGRAM main
