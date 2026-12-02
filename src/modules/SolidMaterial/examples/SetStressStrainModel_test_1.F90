!> author: Shion Shimizu
! date: 2026-12-02
! summary: Hand a model over to a solid material
!
! The material takes the model, and the argument becomes null. A second
! model replaces the first. Handing over the material's own model keeps
! it.

PROGRAM main
USE AbstractSolidMechanicsModel_Class, ONLY: AbstractSolidMechanicsModel_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE MaterialFactory, ONLY: SolidMechanicsModelFactory
USE SolidMaterial_Class, ONLY: SolidMaterial_
USE Test_Method, ONLY: OK

IMPLICIT NONE

TYPE(SolidMaterial_) :: obj
CLASS(AbstractSolidMechanicsModel_), POINTER :: model, first

CALL e%SetQuietMode(math%yes)
CALL obj%Initiate(name="steel")

! Test 1: hand over
model => SolidMechanicsModelFactory("vonMises")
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

NULLIFY (first)
CALL obj%DEALLOCATE()
END PROGRAM main
