!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Initiate a fluid material with and without a model
!
! Initiate sets the name of the material. If stressStrainModel is
! given, it also creates the model with FluidMechanicsModelFactory.
! The model is created but not initiated.
!
! The tests check:
!
! - without stressStrainModel the model pointer stays null,
! - with "NewtonianFluidModel" the model is a NewtonianFluidModel_,
! - the factory ignores the case of the model name.

PROGRAM main
USE AbstractFluidMechanicsModel_Class, ONLY: AbstractFluidMechanicsModel_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FluidMaterial_Class, ONLY: FluidMaterial_
USE GlobalData, ONLY: LGT
USE NewtonianFluidModel_Class, ONLY: NewtonianFluidModel_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(FluidMaterial_) :: obj
CLASS(AbstractFluidMechanicsModel_), POINTER :: model

CALL e%SetQuietMode(math%yes)

! Test 1: no stressStrainModel, no model
BLOCK
  CALL obj%Initiate(name="water")
  model => obj%GetStressStrainModelPointer()
  CALL OK(.NOT. ASSOCIATED(model), "Initiate: no model by default")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 2: stressStrainModel creates a NewtonianFluidModel_
BLOCK
  LOGICAL(LGT) :: isNewtonian, isInit
  CALL obj%Initiate(name="water", stressStrainModel="NewtonianFluidModel")
  model => obj%GetStressStrainModelPointer()
  CALL OK(ASSOCIATED(model), "Initiate: model created")
  isNewtonian = .FALSE.
  isInit = .TRUE.
  IF (ASSOCIATED(model)) THEN
    SELECT TYPE (model)
    TYPE IS (NewtonianFluidModel_)
      isNewtonian = .TRUE.
    END SELECT
    isInit = model%IsInitiated()
  END IF
  CALL OK(isNewtonian, "Initiate: model is NewtonianFluidModel_")
  CALL OK(.NOT. isInit, "Initiate: model not initiated")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 3: model name is not case sensitive
BLOCK
  CALL obj%Initiate(name="oil", stressStrainModel="newtonianFluid")
  model => obj%GetStressStrainModelPointer()
  CALL OK(ASSOCIATED(model), "Initiate: lower-case model name")
  CALL obj%DEALLOCATE()
END BLOCK

model => NULL()
END PROGRAM main
