!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: MeshFacetDataDeallocate frees a vector of MeshFacetData

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE MeshFacetData_Class, ONLY: MeshFacetData_
USE MeshFacetData_Class, ONLY: MeshFacetDataDeallocate
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(MeshFacetData_), ALLOCATABLE :: obj(:)

CALL e%SetQuietMode(math%yes)

! Test 1: an unallocated vector stays unallocated
BLOCK
  CALL MeshFacetDataDeallocate(obj)
  CALL OK(.NOT. ALLOCATED(obj), "unallocated vector: no-op")
END BLOCK

! Test 2: an allocated vector of initiated objects is deallocated
BLOCK
  INTEGER(I4B) :: ii
  ALLOCATE (obj(3))
  DO ii = 1, SIZE(obj)
    CALL obj(ii)%Initiate(n=ii + 1)
  END DO
  CALL OK(obj(3)%SIZE() .EQ. 4, "obj(3) size before deallocate")
  CALL MeshFacetDataDeallocate(obj)
  CALL OK(.NOT. ALLOCATED(obj), "allocated vector: deallocated")
END BLOCK

! Test 3: a vector of size zero is deallocated
BLOCK
  ALLOCATE (obj(0))
  CALL MeshFacetDataDeallocate(obj)
  CALL OK(.NOT. ALLOCATED(obj), "size-zero vector: deallocated")
END BLOCK

END PROGRAM main
