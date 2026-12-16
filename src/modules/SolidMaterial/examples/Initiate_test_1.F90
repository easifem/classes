!> author: Shion Shimizu
! date: 2026-12-02
! summary: Initiate a solid material with a model name
!
! Initiate creates the model of the name. A second Initiate replaces it,
! and the material frees the old model. An unknown name raises an error
! and leaves the material without a model.

PROGRAM main
USE AdditiveDruckerPragerModel_Class, ONLY: AdditiveDruckerPragerModel_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_ERROR
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE LinearElasticModel_Class, ONLY: LinearElasticModel_
USE SolidMaterial_Class, ONLY: SolidMaterial_
USE Test_Method, ONLY: OK

IMPLICIT NONE

TYPE(SolidMaterial_) :: obj
LOGICAL(LGT) :: isok
INTEGER(I4B) :: nerr

CALL e%SetQuietMode(math%yes)

! Test 1: a model name
CALL obj%Initiate(name="soil", stressStrainModel="druckerPrager")
isok = .FALSE.
SELECT TYPE (model => obj%stressStrainModel)
TYPE IS (AdditiveDruckerPragerModel_)
  isok = .TRUE.
END SELECT
CALL OK(isok, "Initiate: druckerPrager")

! Test 2: a second Initiate replaces the model
CALL obj%Initiate(name="soil", stressStrainModel="linearElastic")
isok = .FALSE.
SELECT TYPE (model => obj%stressStrainModel)
TYPE IS (LinearElasticModel_)
  isok = .TRUE.
END SELECT
CALL OK(isok, "Initiate: replaces the model")

! Test 3: no model name, and an unknown name
CALL obj%Initiate(name="soil")
CALL OK(.NOT. ASSOCIATED(obj%stressStrainModel), "Initiate: no model")
CALL e%SetStopOnError(math%no)
nerr = e%GetCounter(EXCEPTION_ERROR)
CALL obj%Initiate(name="soil", stressStrainModel="unknownModel")
CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. nerr + 1 .AND. &
        .NOT. ASSOCIATED(obj%stressStrainModel), "Initiate: unknown name")
CALL e%SetStopOnError(math%yes)

CALL obj%DEALLOCATE()
END PROGRAM main
