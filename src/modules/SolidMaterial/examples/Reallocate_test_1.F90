!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Reallocate vectors of solid materials
!
! SolidMaterialReallocate has two vector forms:
!
! - Reallocate_Vector: an allocatable vector of SolidMaterial_,
! - Reallocate_Ptr_Vector: an allocatable vector of
!   SolidMaterialPointer_.
!
! Both allocate the vector with the given size. The pointer form also
! nullifies every pointer, even when the size does not change.
! It does not deallocate the targets.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE SolidMaterial_Class, ONLY: SolidMaterial_
USE SolidMaterial_Class, ONLY: SolidMaterialDeallocate
USE SolidMaterial_Class, ONLY: SolidMaterialPointer_
USE SolidMaterial_Class, ONLY: SolidMaterialReallocate
USE Test_Method, ONLY: OK
IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: vector of SolidMaterial_
BLOCK
  TYPE(SolidMaterial_), ALLOCATABLE :: vec(:)
  CALL SolidMaterialReallocate(vec, 3)
  CALL OK(SIZE(vec) .EQ. 3, "Reallocate_Vector: not allocated -> 3")
  CALL SolidMaterialReallocate(vec, 3)
  CALL OK(SIZE(vec) .EQ. 3, "Reallocate_Vector: same size")
  CALL SolidMaterialReallocate(vec, 5)
  CALL OK(SIZE(vec) .EQ. 5, "Reallocate_Vector: 3 -> 5")
  CALL SolidMaterialDeallocate(vec)
END BLOCK

! Test 2: vector of SolidMaterialPointer_
BLOCK
  TYPE(SolidMaterialPointer_), ALLOCATABLE :: pvec(:)
  TYPE(SolidMaterial_), TARGET :: mat
  INTEGER(I4B) :: ii
  LOGICAL :: isok

  CALL SolidMaterialReallocate(pvec, 2)
  isok = SIZE(pvec) .EQ. 2
  DO ii = 1, SIZE(pvec)
    isok = isok .AND. .NOT. ASSOCIATED(pvec(ii)%ptr)
  END DO
  CALL OK(isok, "Reallocate_Ptr_Vector: not allocated -> 2, null")

  ! same size: the pointers are nullified, the target stays
  CALL mat%Initiate(name="steel")
  pvec(1)%ptr => mat
  CALL SolidMaterialReallocate(pvec, 2)
  CALL OK(SIZE(pvec) .EQ. 2 .AND. .NOT. ASSOCIATED(pvec(1)%ptr), &
          "Reallocate_Ptr_Vector: same size nullifies")

  pvec(1)%ptr => mat
  CALL SolidMaterialReallocate(pvec, 4)
  isok = SIZE(pvec) .EQ. 4
  DO ii = 1, SIZE(pvec)
    isok = isok .AND. .NOT. ASSOCIATED(pvec(ii)%ptr)
  END DO
  CALL OK(isok, "Reallocate_Ptr_Vector: 2 -> 4, null")

  CALL mat%DEALLOCATE()
  DEALLOCATE (pvec)
END BLOCK

END PROGRAM main
