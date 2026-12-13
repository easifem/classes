!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Get a pointer to one material of a pointer vector
!
! GetFluidMaterialPointer returns obj(materialNo)%ptr.
!
! The tests check:
!
! - the result points to the same material as obj(materialNo)%ptr,
! - the result is null for an empty entry.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FluidMaterial_Class, ONLY: FluidMaterial_
USE FluidMaterial_Class, ONLY: FluidMaterialDeallocate
USE FluidMaterial_Class, ONLY: FluidMaterialPointer_
USE FluidMaterial_Class, ONLY: GetFluidMaterialPointer
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(FluidMaterialPointer_), ALLOCATABLE :: obj(:)
CLASS(FluidMaterial_), POINTER :: ptr

CALL e%SetQuietMode(math%yes)
ALLOCATE (obj(2))
ALLOCATE (obj(1)%ptr)
CALL obj(1)%ptr%Initiate(name="water")

! Test 1: pointer to an existing material
BLOCK
  ptr => GetFluidMaterialPointer(obj, 1)
  CALL OK(ASSOCIATED(ptr, obj(1)%ptr), &
          "GetFluidMaterialPointer: same target as obj(1)%ptr")
END BLOCK

! Test 2: empty entry gives a null pointer
BLOCK
  ptr => GetFluidMaterialPointer(obj, 2)
  CALL OK(.NOT. ASSOCIATED(ptr), "GetFluidMaterialPointer: null entry")
END BLOCK

ptr => NULL()
CALL FluidMaterialDeallocate(obj)
END PROGRAM main
