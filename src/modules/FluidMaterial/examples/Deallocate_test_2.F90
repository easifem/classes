!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Deallocate a fluid material, a vector and a pointer vector
!
! DEALLOCATE resets the material and frees its stressStrainModel.
! FluidMaterialDeallocate also frees a vector of FluidMaterial_ and a
! vector of FluidMaterialPointer_.
!
! The tests check:
!
! - the model pointer is null after DEALLOCATE,
! - the material can be initiated again with a model,
! - a vector of materials is no longer allocated,
! - a vector of pointers is no longer allocated,
! - an unallocated vector is accepted.

PROGRAM main
USE AbstractFluidMechanicsModel_Class, ONLY: AbstractFluidMechanicsModel_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FluidMaterial_Class, ONLY: FluidMaterial_
USE FluidMaterial_Class, ONLY: FluidMaterialDeallocate
USE FluidMaterial_Class, ONLY: FluidMaterialPointer_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(FluidMaterial_) :: obj
CLASS(AbstractFluidMechanicsModel_), POINTER :: model

CALL e%SetQuietMode(math%yes)

! Test 1: DEALLOCATE frees the model
BLOCK
  CALL obj%Initiate(name="water", stressStrainModel="NewtonianFluidModel")
  CALL obj%DEALLOCATE()
  model => obj%GetStressStrainModelPointer()
  CALL OK(.NOT. ASSOCIATED(model), "Deallocate: model is null")
END BLOCK

! Test 2: the material can be initiated again
BLOCK
  CALL obj%Initiate(name="oil", stressStrainModel="NewtonianFluidModel")
  model => obj%GetStressStrainModelPointer()
  CALL OK(ASSOCIATED(model), "Deallocate: initiate again")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 3: vector of FluidMaterial_
BLOCK
  TYPE(FluidMaterial_), ALLOCATABLE :: vec(:)
  ALLOCATE (vec(2))
  CALL vec(1)%Initiate(name="water", &
                       stressStrainModel="NewtonianFluidModel")
  CALL vec(2)%Initiate(name="oil")
  CALL FluidMaterialDeallocate(vec)
  CALL OK(.NOT. ALLOCATED(vec), "Deallocate_Vector: not allocated")
END BLOCK

! Test 4: vector of FluidMaterialPointer_
BLOCK
  TYPE(FluidMaterialPointer_), ALLOCATABLE :: vec(:)
  ALLOCATE (vec(2))
  ALLOCATE (vec(1)%ptr)
  CALL vec(1)%ptr%Initiate(name="water")
  CALL FluidMaterialDeallocate(vec)
  CALL OK(.NOT. ALLOCATED(vec), "Deallocate_Ptr_Vector: not allocated")
END BLOCK

! Test 5: an unallocated vector is accepted
BLOCK
  TYPE(FluidMaterial_), ALLOCATABLE :: vec(:)
  CALL FluidMaterialDeallocate(vec)
  CALL OK(.NOT. ALLOCATED(vec), "Deallocate_Vector: unallocated input")
END BLOCK

model => NULL()
END PROGRAM main
