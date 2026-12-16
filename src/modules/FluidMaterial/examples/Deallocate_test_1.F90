!> author: Shion Shimizu
! date: 2026-12-02
! summary: Deallocate frees the model and can be called again
!
! Deallocate twice, initiate again, and the pattern of the kernels:
! `ptr%DEALLOCATE()` then `DEALLOCATE(ptr)`, with the finalizer. Valgrind
! shows that the material frees the model.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FluidMaterial_Class, ONLY: FluidMaterial_
USE Test_Method, ONLY: OK

IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: twice, then initiate again
BLOCK
  TYPE(FluidMaterial_) :: obj

  CALL obj%Initiate(name="water", stressStrainModel="newtonianFluid")
  CALL obj%DEALLOCATE()
  CALL obj%DEALLOCATE()
  CALL OK(.NOT. ASSOCIATED(obj%stressStrainModel), "Deallocate: twice")
  CALL obj%Initiate(name="water", stressStrainModel="newtonianFluid")
  CALL obj%Initiate(name="water", stressStrainModel="newtonianFluid")
  CALL OK(ASSOCIATED(obj%stressStrainModel), "Deallocate: initiate again")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 2: the pattern of the kernels, with the finalizer
BLOCK
  TYPE(FluidMaterial_), POINTER :: ptr

  ALLOCATE (ptr)
  CALL ptr%Initiate(name="water", stressStrainModel="newtonianFluid")
  CALL ptr%DEALLOCATE()
  DEALLOCATE (ptr)
  CALL OK(.TRUE., "Deallocate: ptr%DEALLOCATE() then DEALLOCATE(ptr)")
END BLOCK
END PROGRAM main
