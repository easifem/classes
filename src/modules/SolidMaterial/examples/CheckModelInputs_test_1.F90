!> author: Shion Shimizu
! date: 2026-12-04
! summary: Check that the inputs of the model are properties of the material
!
! Each table of `toml/check_model_inputs.toml` is a material with one
! problem. `ImportFromToml` runs the check once, and a second call of
! `CheckModelInputs` gives the same errors and warnings again.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_ERROR
USE ExceptionHandler_Class, ONLY: EXCEPTION_WARNING
USE GlobalData, ONLY: I4B
USE SolidMaterial_Class, ONLY: SolidMaterial_
USE Test_Method, ONLY: OK

IMPLICIT NONE

CALL e%SetQuietMode(math%yes)
CALL e%SetStopOnError(math%no)

CALL CheckTable("good", 0_I4B, 0_I4B)
CALL CheckTable("missingProperty", 1_I4B, 0_I4B)
CALL CheckTable("missingRequired", 1_I4B, 0_I4B)
CALL CheckTable("wrongSize", 1_I4B, 0_I4B)
CALL CheckTable("unusedInput", 0_I4B, 1_I4B)
CALL CheckTable("noModel", 0_I4B, 0_I4B)

CALL e%SetStopOnError(math%yes)

CONTAINS

!> Import the material of `tomlName`, then check it again: both give
! `nerr` errors and `nwarn` warnings

SUBROUTINE CheckTable(tomlName, nerr, nwarn)
  CHARACTER(*), INTENT(IN) :: tomlName
  INTEGER(I4B), INTENT(IN) :: nerr
  INTEGER(I4B), INTENT(IN) :: nwarn

  CHARACTER(*), PARAMETER :: filename = "./toml/check_model_inputs.toml"
  TYPE(SolidMaterial_) :: obj
  INTEGER(I4B) :: e0, w0, e1, w1

  e0 = e%GetCounter(EXCEPTION_ERROR)
  w0 = e%GetCounter(EXCEPTION_WARNING)
  CALL obj%ImportFromToml(tomlName=tomlName, filename=filename)
  e1 = e%GetCounter(EXCEPTION_ERROR)
  w1 = e%GetCounter(EXCEPTION_WARNING)
  CALL OK(e1 - e0 .EQ. nerr .AND. w1 - w0 .EQ. nwarn, &
          "ImportFromToml checks "//tomlName)

  CALL obj%CheckModelInputs()
  CALL OK(e%GetCounter(EXCEPTION_ERROR) - e1 .EQ. nerr .AND. &
          e%GetCounter(EXCEPTION_WARNING) - w1 .EQ. nwarn, &
          "CheckModelInputs: "//tomlName)

  CALL obj%DEALLOCATE()
END SUBROUTINE CheckTable
END PROGRAM main
