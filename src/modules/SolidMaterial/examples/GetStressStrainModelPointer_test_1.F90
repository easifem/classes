!> author: Shion Shimizu
! date: 2026-12-02
! summary: Pointer to the model of a solid material
!
! The pointer is the model of the material, or null without a model.

PROGRAM main
USE AbstractSolidMechanicsModel_Class, ONLY: AbstractSolidMechanicsModel_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE SolidMaterial_Class, ONLY: SolidMaterial_
USE Test_Method, ONLY: OK

IMPLICIT NONE

TYPE(SolidMaterial_) :: obj
CLASS(AbstractSolidMechanicsModel_), POINTER :: model

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(name="steel")
model => obj%GetStressStrainModelPointer()
CALL OK(.NOT. ASSOCIATED(model), "GetStressStrainModelPointer: no model")

CALL obj%Initiate(name="steel", stressStrainModel="vonMises")
model => obj%GetStressStrainModelPointer()
CALL OK(ASSOCIATED(model, obj%stressStrainModel), &
        "GetStressStrainModelPointer: the model")

NULLIFY (model)
CALL obj%DEALLOCATE()
END PROGRAM main
