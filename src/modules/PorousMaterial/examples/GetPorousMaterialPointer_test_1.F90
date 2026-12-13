!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Get a material pointer from a vector of pointers
!
! GetPorousMaterialPointer(obj, materialNo) (obj_GetPorousMaterialPointer)
! returns obj(materialNo)%ptr. It does not copy the material.
!
! The tests check that:
!
! - the result points to the same target as obj(materialNo)%ptr,
! - a null entry gives a null result.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE PorousMaterial_Class, ONLY: AddPorousMaterial
USE PorousMaterial_Class, ONLY: GetPorousMaterialPointer
USE PorousMaterial_Class, ONLY: PorousMaterial_
USE PorousMaterial_Class, ONLY: PorousMaterialDeallocate
USE PorousMaterial_Class, ONLY: PorousMaterialPointer_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(PorousMaterialPointer_), ALLOCATABLE :: obj(:)
CLASS(PorousMaterial_), POINTER :: ptr

CALL e%SetQuietMode(math%yes)
ALLOCATE (obj(2))
CALL AddPorousMaterial(obj=obj, tMaterials=2, materialNo=1, &
                       materialName="PorousMaterial")

! Test 1: same target
BLOCK
  ptr => GetPorousMaterialPointer(obj=obj, materialNo=1)
  CALL OK(ASSOCIATED(ptr, obj(1)%ptr), &
          "GetPorousMaterialPointer: same target")
END BLOCK

! Test 2: null entry
BLOCK
  ptr => GetPorousMaterialPointer(obj=obj, materialNo=2)
  CALL OK(.NOT. ASSOCIATED(ptr), "GetPorousMaterialPointer: null entry")
END BLOCK

ptr => NULL()
CALL PorousMaterialDeallocate(obj)
END PROGRAM main
