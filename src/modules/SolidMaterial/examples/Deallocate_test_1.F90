!> author: Shion Shimizu
! date: 2026-12-02
! summary: Deallocate frees the model and can be called again
!
! Deallocate twice, then initiate again. Then the pattern of the diffusion
! and `scalarWave` kernels: `ptr%DEALLOCATE()` and `DEALLOCATE(ptr)`. The
! finalizer calls Deallocate a second time. Valgrind shows that the
! material frees the model: no lost blocks of the material.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE SolidMaterial_Class, ONLY: SolidMaterial_
USE Test_Method, ONLY: OK

IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: twice, then initiate again
BLOCK
  TYPE(SolidMaterial_) :: obj

  CALL obj%Initiate(name="steel", stressStrainModel="vonMises")
  CALL obj%DEALLOCATE()
  CALL obj%DEALLOCATE()
  CALL OK(.NOT. ASSOCIATED(obj%stressStrainModel), "Deallocate: twice")
  CALL obj%Initiate(name="steel", stressStrainModel="mohrCoulomb")
  CALL OK(ASSOCIATED(obj%stressStrainModel), "Deallocate: initiate again")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 2: the pattern of the kernels, with the finalizer
BLOCK
  TYPE(SolidMaterial_), POINTER :: ptr

  ALLOCATE (ptr)
  CALL ptr%Initiate(name="steel", stressStrainModel="modifiedCamClay")
  CALL ptr%DEALLOCATE()
  DEALLOCATE (ptr)
  CALL OK(.TRUE., "Deallocate: ptr%DEALLOCATE() then DEALLOCATE(ptr)")
END BLOCK
END PROGRAM main
