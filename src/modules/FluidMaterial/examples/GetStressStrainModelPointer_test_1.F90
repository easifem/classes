!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Get the stress-strain model of a fluid material
!
! GetStressStrainModelPointer returns the model pointer of the
! material. Use it to initiate or set the model after Initiate.
!
! The tests check:
!
! - the pointer is null for a new material,
! - the pointer is associated after Initiate with a model,
! - two calls return the same target.

PROGRAM main
USE AbstractFluidMechanicsModel_Class, ONLY: AbstractFluidMechanicsModel_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FluidMaterial_Class, ONLY: FluidMaterial_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(FluidMaterial_) :: obj
CLASS(AbstractFluidMechanicsModel_), POINTER :: model1, model2

CALL e%SetQuietMode(math%yes)

! Test 1: new material has no model
BLOCK
  model1 => obj%GetStressStrainModelPointer()
  CALL OK(.NOT. ASSOCIATED(model1), &
          "GetStressStrainModelPointer: null for a new material")
END BLOCK

CALL obj%Initiate(name="water", stressStrainModel="NewtonianFluidModel")

! Test 2: model is associated after Initiate
BLOCK
  model1 => obj%GetStressStrainModelPointer()
  CALL OK(ASSOCIATED(model1), &
          "GetStressStrainModelPointer: associated after Initiate")
END BLOCK

! Test 3: two calls give the same target
BLOCK
  model2 => obj%GetStressStrainModelPointer()
  CALL OK(ASSOCIATED(model1, model2), &
          "GetStressStrainModelPointer: same target")
END BLOCK

model1 => NULL()
model2 => NULL()
CALL obj%DEALLOCATE()
END PROGRAM main
