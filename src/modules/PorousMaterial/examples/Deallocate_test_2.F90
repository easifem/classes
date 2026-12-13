!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Deallocate vectors of porous materials
!
! PorousMaterialDeallocate has two vector versions:
!
! - Deallocate_Vector, for an allocatable TYPE(PorousMaterial_) obj(:).
!   It deallocates each entry, then the vector.
! - Deallocate_Ptr_Vector, for an allocatable
!   TYPE(PorousMaterialPointer_) obj(:). It deallocates the data of each
!   associated entry, nullifies its pointer, then deallocates the vector.
!
! Both return at once when obj is not allocated.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE PorousMaterial_Class, ONLY: AddPorousMaterial
USE PorousMaterial_Class, ONLY: PorousMaterial_
USE PorousMaterial_Class, ONLY: PorousMaterialDeallocate
USE PorousMaterial_Class, ONLY: PorousMaterialPointer_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: vector of materials
BLOCK
  TYPE(PorousMaterial_), ALLOCATABLE :: obj(:)
  ALLOCATE (obj(2))
  CALL obj(1)%Initiate(name="sand", capillaryModel="Gardner")
  CALL obj(2)%Initiate(name="clay")
  CALL PorousMaterialDeallocate(obj)
  CALL OK(.NOT. ALLOCATED(obj), "Deallocate_Vector: obj deallocated")
  CALL PorousMaterialDeallocate(obj)
  CALL OK(.NOT. ALLOCATED(obj), "Deallocate_Vector: not allocated input")
END BLOCK

! Test 2: vector of pointers
BLOCK
  TYPE(PorousMaterialPointer_), ALLOCATABLE :: obj(:)
  ALLOCATE (obj(2))
  CALL AddPorousMaterial(obj=obj, tMaterials=2, materialNo=1, &
                         materialName="PorousMaterial")
  CALL obj(1)%ptr%Initiate(name="sand", capillaryModel="Gardner")
  CALL PorousMaterialDeallocate(obj)
  CALL OK(.NOT. ALLOCATED(obj), "Deallocate_Ptr_Vector: obj deallocated")
  CALL PorousMaterialDeallocate(obj)
  CALL OK(.NOT. ALLOCATED(obj), &
          "Deallocate_Ptr_Vector: not allocated input")
END BLOCK

END PROGRAM main
