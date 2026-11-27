!> author: Shion Shimizu
! date: 2026-11-27
! summary: Check the options of the model
!
! The model name and the elastic law must be valid. The deprecated
! Sekiguchi-Ohta name is not valid.

PROGRAM main
USE AdditiveCamClayModel_Class, ONLY: AdditiveCamClayModel_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK

IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: known, unknown name, unknown law
BLOCK
  TYPE(AdditiveCamClayModel_) :: obj
  LOGICAL(LGT) :: isok
  CHARACTER(:), ALLOCATABLE :: msg

  CALL obj%ImportFromToml(tomlName="mcc", filename="./toml/model.toml")
  CALL obj%ValidateModel(isok=isok, msg=msg)
  CALL OK(isok .AND. LEN(msg) .EQ. 0, "ValidateModel: modifiedCamClay")

  CALL obj%ImportFromToml(tomlName="sekiguchiOhta", &
                          filename="./toml/model.toml")
  CALL obj%ValidateModel(isok=isok, msg=msg)
  CALL OK(.NOT. isok .AND. INDEX(msg, "model name") .GT. 0, &
          "ValidateModel: unknown model name")

  CALL obj%ImportFromToml(tomlName="linear", filename="./toml/model.toml")
  CALL obj%ValidateModel(isok=isok, msg=msg)
  CALL OK(.NOT. isok .AND. INDEX(msg, "elasticity") .GT. 0, &
          "ValidateModel: unknown elastic law")
END BLOCK
END PROGRAM main
