!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing MeshSelectionReallocate and MeshSelectionDeallocate
!
! Both routines have one version for a vector of MeshSelection_ and one
! for a vector of MeshSelectionPointer_.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE MeshSelection_Class, ONLY: MeshSelection_
USE MeshSelection_Class, ONLY: MeshSelectionDeallocate
USE MeshSelection_Class, ONLY: MeshSelectionPointer_
USE MeshSelection_Class, ONLY: MeshSelectionReallocate
USE Test_Method, ONLY: OK
IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: vector of MeshSelection_, same size keeps the data
BLOCK
  TYPE(MeshSelection_), ALLOCATABLE :: vec(:)

  CALL MeshSelectionReallocate(vec, 2_I4B)
  CALL OK(SIZE(vec) .EQ. 2, "vector: allocates")
  CALL OK(.NOT. vec(1)%IsInitiated(), "vector: new items")

  CALL vec(2)%Initiate()
  CALL vec(2)%Add(dim=1, meshID=[3])
  CALL MeshSelectionReallocate(vec, 2_I4B)
  CALL OK(vec(2)%IsInitiated(), "vector: same size keeps items")
  CALL OK(ALL(vec(2)%GetMeshID(dim=1) .EQ. [3]), &
          "vector: same size keeps data")
END BLOCK

! Test 2: vector of MeshSelection_, new size gives new items
BLOCK
  TYPE(MeshSelection_), ALLOCATABLE :: vec(:)

  CALL MeshSelectionReallocate(vec, 2_I4B)
  CALL vec(1)%Initiate()
  CALL MeshSelectionReallocate(vec, 3_I4B)
  CALL OK(SIZE(vec) .EQ. 3, "vector: new size")
  CALL OK(.NOT. vec(1)%IsInitiated(), "vector: new size, new items")

  CALL MeshSelectionDeallocate(vec)
  CALL OK(.NOT. ALLOCATED(vec), "vector: Deallocate")
END BLOCK

! Test 3: vector of pointers, the pointers are not associated
BLOCK
  TYPE(MeshSelectionPointer_), ALLOCATABLE :: pvec(:)
  TYPE(MeshSelection_), TARGET :: sel

  CALL MeshSelectionReallocate(pvec, 2_I4B)
  CALL OK(SIZE(pvec) .EQ. 2, "pointer: allocates")
  CALL OK(.NOT. ASSOCIATED(pvec(1)%ptr), "pointer: not associated")

  pvec(1)%ptr => sel
  CALL MeshSelectionReallocate(pvec, 2_I4B)
  CALL OK(.NOT. ASSOCIATED(pvec(1)%ptr), &
          "pointer: same size nullifies the pointers")

  CALL MeshSelectionReallocate(pvec, 4_I4B)
  CALL OK(SIZE(pvec) .EQ. 4, "pointer: new size")
  CALL OK(.NOT. ASSOCIATED(pvec(4)%ptr), "pointer: new size, nullified")

  CALL MeshSelectionDeallocate(pvec)
  CALL OK(.NOT. ALLOCATED(pvec), "pointer: Deallocate")
END BLOCK

! Test 4: Deallocate of a pointer vector deallocates the targets
BLOCK
  TYPE(MeshSelectionPointer_), ALLOCATABLE :: pvec(:)
  TYPE(MeshSelection_), TARGET :: sel

  CALL sel%Initiate()
  CALL sel%Add(dim=2, meshID=[1])
  CALL MeshSelectionReallocate(pvec, 1_I4B)
  pvec(1)%ptr => sel
  CALL MeshSelectionDeallocate(pvec)
  CALL OK(.NOT. ALLOCATED(pvec), "target: vector is deallocated")
  CALL OK(.NOT. sel%IsInitiated(), "target: data is deallocated")
END BLOCK

END PROGRAM main
