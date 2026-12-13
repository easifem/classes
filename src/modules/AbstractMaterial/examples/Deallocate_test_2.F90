!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Deallocate a vector of materials or of material pointers
!
! AbstractMaterial_ is abstract. The test uses an empty child type.
! AbstractMaterialDeallocate also takes:
!
! - an allocatable vector of materials (obj_Deallocate_Vector),
! - an allocatable vector of AbstractMaterialPointer_
!   (obj_Deallocate_Ptr_Vector).
!
! The tests check that each vector is deallocated, that the targets
! of the pointers are cleaned but not deallocated, and that an
! unallocated vector is accepted.

PROGRAM main
USE AbstractMaterial_Class, ONLY: AbstractMaterial_
USE AbstractMaterial_Class, ONLY: AbstractMaterialDeallocate
USE AbstractMaterial_Class, ONLY: AbstractMaterialInitiate
USE AbstractMaterial_Class, ONLY: AbstractMaterialPointer_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE, EXTENDS(AbstractMaterial_) :: TestMaterial_
END TYPE TestMaterial_

CALL e%SetQuietMode(math%yes)

! Test 1: vector of materials
BLOCK
  CLASS(AbstractMaterial_), ALLOCATABLE :: vec(:)
  INTEGER(I4B) :: ii
  ALLOCATE (TestMaterial_ :: vec(2))
  DO ii = 1, 2
    CALL AbstractMaterialInitiate(vec(ii), name="steel")
    CALL vec(ii)%AddMaterial(name="density")
  END DO
  CALL AbstractMaterialDeallocate(vec)
  CALL OK(.NOT. ALLOCATED(vec), "Deallocate_Vector: deallocated")
END BLOCK

! Test 2: vector of pointers, targets are cleaned and kept
BLOCK
  TYPE(AbstractMaterialPointer_), ALLOCATABLE :: vec(:)
  TYPE(TestMaterial_), TARGET :: mat
  CALL AbstractMaterialInitiate(mat, name="steel")
  CALL mat%AddMaterial(name="density")
  ALLOCATE (vec(2))
  vec(1)%ptr => mat
  CALL AbstractMaterialDeallocate(vec)
  CALL OK(.NOT. ALLOCATED(vec), "Deallocate_Ptr_Vector: deallocated")
  CALL OK(.NOT. mat%IsMaterialPresent("density"), &
          "Deallocate_Ptr_Vector: target cleaned")
END BLOCK

! Test 3: unallocated vectors are accepted
BLOCK
  CLASS(AbstractMaterial_), ALLOCATABLE :: vec1(:)
  TYPE(AbstractMaterialPointer_), ALLOCATABLE :: vec2(:)
  CALL AbstractMaterialDeallocate(vec1)
  CALL AbstractMaterialDeallocate(vec2)
  CALL OK(.NOT. ALLOCATED(vec1) .AND. .NOT. ALLOCATED(vec2), &
          "Deallocate: unallocated vectors")
END BLOCK

END PROGRAM main
