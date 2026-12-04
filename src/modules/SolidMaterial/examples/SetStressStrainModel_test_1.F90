!> author: Shion Shimizu
! date: 2026-12-02
! summary: Hand a model over to a solid material
!
! The material takes the model, and the argument becomes null. A second
! model replaces the first. Handing over the material's own model keeps
! it. The material checks the inputs of a model that it takes.

PROGRAM main
USE AbstractSolidMechanicsModel_Class, ONLY: AbstractSolidMechanicsModel_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_ERROR
USE GlobalData, ONLY: I4B
USE MaterialFactory, ONLY: SolidMechanicsModelFactory
USE SolidMaterial_Class, ONLY: SolidMaterial_
USE Test_Method, ONLY: OK

IMPLICIT NONE

TYPE(SolidMaterial_) :: obj
CLASS(AbstractSolidMechanicsModel_), POINTER :: model, first
INTEGER(I4B) :: nerr

CALL e%SetQuietMode(math%yes)
CALL obj%Initiate(name="steel")

! Test 1: hand over
model => SolidMechanicsModelFactory("linearElastic")
first => model
CALL obj%SetStressStrainModel(model)
CALL OK(.NOT. ASSOCIATED(model) .AND. &
        ASSOCIATED(obj%stressStrainModel, first), &
        "SetStressStrainModel: the material takes the model")

! Test 2: the material's own model again
model => obj%stressStrainModel
CALL obj%SetStressStrainModel(model)
CALL OK(ASSOCIATED(obj%stressStrainModel, first), &
        "SetStressStrainModel: own model kept")

! Test 3: a second model replaces the first
model => SolidMechanicsModelFactory("linearElastic")
first => model
CALL obj%SetStressStrainModel(model)
CALL OK(ASSOCIATED(obj%stressStrainModel, first), &
        "SetStressStrainModel: replaces the model")

! Test 4: a von Mises model without the name of its yield stress
CALL e%SetStopOnError(math%no)
nerr = e%GetCounter(EXCEPTION_ERROR)
model => SolidMechanicsModelFactory("vonMises")
CALL obj%SetStressStrainModel(model)
CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. nerr + 1, &
        "SetStressStrainModel: checks the inputs of the model")
CALL e%SetStopOnError(math%yes)

NULLIFY (first)
CALL obj%DEALLOCATE()
END PROGRAM main
