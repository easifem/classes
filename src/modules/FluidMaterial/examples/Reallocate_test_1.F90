!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Reallocate a vector and a pointer vector of fluid materials
!
! FluidMaterialReallocate allocates a vector of FluidMaterial_ or of
! FluidMaterialPointer_ to the given size.
!
! The tests check:
!
! - an unallocated vector gets the new size,
! - an allocated vector gets a new, different size,
! - a pointer vector gets the new size, with null pointers.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FluidMaterial_Class, ONLY: FluidMaterial_
USE FluidMaterial_Class, ONLY: FluidMaterialDeallocate
USE FluidMaterial_Class, ONLY: FluidMaterialPointer_
USE FluidMaterial_Class, ONLY: FluidMaterialReallocate
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK
IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: vector of FluidMaterial_
BLOCK
  TYPE(FluidMaterial_), ALLOCATABLE :: vec(:)
  CALL FluidMaterialReallocate(vec, 3_I4B)
  CALL OK(ALLOCATED(vec), "Reallocate_Vector: allocated")
  CALL OK(SIZE(vec) .EQ. 3, "Reallocate_Vector: size 3")
  CALL FluidMaterialReallocate(vec, 5_I4B)
  CALL OK(SIZE(vec) .EQ. 5, "Reallocate_Vector: new size 5")
  CALL FluidMaterialDeallocate(vec)
END BLOCK

! Test 2: vector of FluidMaterialPointer_
BLOCK
  TYPE(FluidMaterialPointer_), ALLOCATABLE :: vec(:)
  INTEGER(I4B) :: ii
  LOGICAL(LGT) :: allNull
  CALL FluidMaterialReallocate(vec, 2_I4B)
  CALL OK(SIZE(vec) .EQ. 2, "Reallocate_Ptr_Vector: size 2")
  CALL FluidMaterialReallocate(vec, 4_I4B)
  CALL OK(SIZE(vec) .EQ. 4, "Reallocate_Ptr_Vector: new size 4")
  allNull = .TRUE.
  DO ii = 1, SIZE(vec)
    IF (ASSOCIATED(vec(ii)%ptr)) allNull = .FALSE.
  END DO
  CALL OK(allNull, "Reallocate_Ptr_Vector: pointers are null")
  CALL FluidMaterialDeallocate(vec)
END BLOCK

END PROGRAM main
