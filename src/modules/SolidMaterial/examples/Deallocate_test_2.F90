!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Deallocate vectors of solid materials
!
! SolidMaterialDeallocate has two vector forms:
!
! - Deallocate_Vector: an allocatable vector of SolidMaterial_,
! - Deallocate_Ptr_Vector: an allocatable vector of
!   SolidMaterialPointer_.
!
! Both deallocate each entry and then the vector. Both do nothing
! for a vector that is not allocated.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE SolidMaterial_Class, ONLY: SolidMaterial_
USE SolidMaterial_Class, ONLY: SolidMaterialDeallocate
USE SolidMaterial_Class, ONLY: SolidMaterialPointer_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: vector of SolidMaterial_
BLOCK
  TYPE(SolidMaterial_), ALLOCATABLE :: vec(:)
  ALLOCATE (vec(2))
  CALL vec(1)%Initiate(name="steel", &
                       stressStrainModel="LinearElasticModel")
  CALL vec(2)%Initiate(name="rubber")
  CALL SolidMaterialDeallocate(vec)
  CALL OK(.NOT. ALLOCATED(vec), "Deallocate_Vector: not allocated")
  ! a second call does nothing
  CALL SolidMaterialDeallocate(vec)
  CALL OK(.NOT. ALLOCATED(vec), "Deallocate_Vector: empty input")
END BLOCK

! Test 2: vector of SolidMaterialPointer_
BLOCK
  TYPE(SolidMaterialPointer_), ALLOCATABLE :: pvec(:)
  ALLOCATE (pvec(3))
  ALLOCATE (pvec(1)%ptr)
  CALL pvec(1)%ptr%Initiate(name="steel", &
                            stressStrainModel="LinearElasticModel")
  ! pvec(2) and pvec(3) stay null
  CALL SolidMaterialDeallocate(pvec)
  CALL OK(.NOT. ALLOCATED(pvec), "Deallocate_Ptr_Vector: not allocated")
  CALL SolidMaterialDeallocate(pvec)
  CALL OK(.NOT. ALLOCATED(pvec), "Deallocate_Ptr_Vector: empty input")
END BLOCK

END PROGRAM main
