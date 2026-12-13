!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Reallocate vectors of porous materials
!
! PorousMaterialReallocate(obj, tsize) has two versions:
!
! - Reallocate_Vector, for an allocatable TYPE(PorousMaterial_) obj(:),
! - Reallocate_Ptr_Vector, for an allocatable
!   TYPE(PorousMaterialPointer_) obj(:).
!
! Both allocate obj with tsize entries when it is not allocated, and
! reallocate it when its size differs from tsize. When the size is
! already tsize, Reallocate_Vector keeps the entries, while
! Reallocate_Ptr_Vector nullifies all pointers. Nullifying does not
! deallocate the targets, so the test keeps its own pointer to free
! the material.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE PorousMaterial_Class, ONLY: AddPorousMaterial
USE PorousMaterial_Class, ONLY: PorousMaterial_
USE PorousMaterial_Class, ONLY: PorousMaterialDeallocate
USE PorousMaterial_Class, ONLY: PorousMaterialPointer_
USE PorousMaterial_Class, ONLY: PorousMaterialReallocate
USE Test_Method, ONLY: OK
IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: vector of materials
BLOCK
  TYPE(PorousMaterial_), ALLOCATABLE :: obj(:)
  CALL PorousMaterialReallocate(obj, 2)
  CALL OK(SIZE(obj) .EQ. 2, "Reallocate_Vector: allocate 2")
  CALL obj(1)%Initiate(name="sand", capillaryModel="Gardner")
  CALL PorousMaterialReallocate(obj, 2)
  CALL OK(obj(1)%IsCapillaryModelAssociated(), &
          "Reallocate_Vector: same size keeps entries")
  CALL PorousMaterialReallocate(obj, 3)
  CALL OK(SIZE(obj) .EQ. 3, "Reallocate_Vector: new size 3")
  CALL OK(.NOT. obj(1)%IsCapillaryModelAssociated(), &
          "Reallocate_Vector: new size gives new entries")
  CALL PorousMaterialDeallocate(obj)
END BLOCK

! Test 2: vector of pointers
BLOCK
  TYPE(PorousMaterialPointer_), ALLOCATABLE :: obj(:)
  CLASS(PorousMaterial_), POINTER :: keep
  CALL PorousMaterialReallocate(obj, 2)
  CALL OK(SIZE(obj) .EQ. 2, "Reallocate_Ptr_Vector: allocate 2")
  CALL OK(.NOT. ASSOCIATED(obj(1)%ptr) .AND. &
          .NOT. ASSOCIATED(obj(2)%ptr), &
          "Reallocate_Ptr_Vector: null pointers")

  CALL AddPorousMaterial(obj=obj, tMaterials=2, materialNo=1, &
                         materialName="PorousMaterial")
  keep => obj(1)%ptr
  CALL PorousMaterialReallocate(obj, 2)
  CALL OK(.NOT. ASSOCIATED(obj(1)%ptr), &
          "Reallocate_Ptr_Vector: same size nullifies pointers")

  CALL PorousMaterialReallocate(obj, 4)
  CALL OK(SIZE(obj) .EQ. 4, "Reallocate_Ptr_Vector: new size 4")

  CALL keep%DEALLOCATE()
  DEALLOCATE (keep)
  CALL PorousMaterialDeallocate(obj)
END BLOCK

END PROGRAM main
