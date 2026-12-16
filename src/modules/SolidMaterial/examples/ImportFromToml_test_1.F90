!> author: Shion Shimizu
! date: 2026-12-02
! summary: Import a solid material and its model from toml
!
! The key name of the table of the model selects the model; without it the
! table name does. A missing table is an error, and a material without
! `stressStrainModel` has no model. A second import replaces the model.

PROGRAM main
USE AbstractSolidMechanicsModel_Class, ONLY: AbstractSolidMechanicsModel_
USE AdditiveVonMisesModel_Class, ONLY: AdditiveVonMisesModel_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_ERROR
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE LinearElasticModel_Class, ONLY: LinearElasticModel_
USE SolidMaterial_Class, ONLY: SolidMaterial_
USE Test_Method, ONLY: OK

IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./toml/material.toml"
TYPE(SolidMaterial_) :: obj
INTEGER(I4B) :: nerr

CALL e%SetQuietMode(math%yes)

! Test 1: the key name selects von Mises
CALL obj%ImportFromToml(tomlName="byName", filename=filename)
CALL OK(ModelKind(obj%GetStressStrainModelPointer()) .EQ. 2 .AND. &
        obj%IsMaterialPresent("E"), "ImportFromToml: key name")

! Test 2: the table name selects linear elastic (and replaces the model)
CALL obj%ImportFromToml(tomlName="byTable", filename=filename)
CALL OK(ModelKind(obj%GetStressStrainModelPointer()) .EQ. 1, &
        "ImportFromToml: table name")

! Test 3: a missing table is an error, the material has no model
CALL e%SetStopOnError(math%no)
nerr = e%GetCounter(EXCEPTION_ERROR)
CALL obj%ImportFromToml(tomlName="noTable", filename=filename)
CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. nerr + 1 .AND. &
        .NOT. ASSOCIATED(obj%GetStressStrainModelPointer()), &
        "ImportFromToml: missing table")
CALL e%SetStopOnError(math%yes)

! Test 4: no stressStrainModel
CALL obj%ImportFromToml(tomlName="noModel", filename=filename)
CALL OK(.NOT. ASSOCIATED(obj%GetStressStrainModelPointer()), &
        "ImportFromToml: no model")

CALL obj%DEALLOCATE()

CONTAINS

!> 1 linear elastic, 2 von Mises, 0 otherwise or null

FUNCTION ModelKind(model) RESULT(ans)
  CLASS(AbstractSolidMechanicsModel_), POINTER, INTENT(IN) :: model
  INTEGER(I4B) :: ans

  ans = 0
  IF (.NOT. ASSOCIATED(model)) RETURN
  SELECT TYPE (model)
  TYPE IS (LinearElasticModel_)
    ans = 1
  TYPE IS (AdditiveVonMisesModel_)
    ans = 2
  END SELECT
END FUNCTION ModelKind
END PROGRAM main
