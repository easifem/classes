!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Deallocate an element and a vector of element pointers

PROGRAM main
USE AbstractOneDimFE_Class, ONLY: AbstractOneDimFEPointer_
USE AbstractOneDimFE_Class, ONLY: DEALLOCATE
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE OneDimHierarchicalFE_Class, ONLY: OneDimHierarchicalFE_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(OneDimHierarchicalFE_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: Deallocate resets the element
BLOCK
  CALL obj%Initiate(baseContinuity="H1", baseInterpolation="Hierarchy", &
                    order=4_I4B)
  CALL obj%DEALLOCATE()
  CALL OK(.NOT. obj%IsInitiated(), "element is not initiated")
  CALL OK(obj%GetOrder() .EQ. 0_I4B, "order is reset to 0")
END BLOCK

! Test 2: Deallocate a vector of pointers
! The vector does not own its targets. The caller keeps `fe` and frees
! the targets at the end.
BLOCK
  TYPE(AbstractOneDimFEPointer_), ALLOCATABLE :: vec(:)
  TYPE(OneDimHierarchicalFE_), TARGET :: fe(2)
  INTEGER(I4B) :: ii

  ALLOCATE (vec(2))
  DO ii = 1, 2
    CALL fe(ii)%Initiate(baseContinuity="H1", &
                         baseInterpolation="Hierarchy", order=ii)
    vec(ii)%ptr => fe(ii)
  END DO

  CALL DEALLOCATE(vec)

  CALL OK(.NOT. ALLOCATED(vec), "vector is deallocated")
  CALL OK(.NOT. fe(1)%IsInitiated(), "target 1 is reset")
  CALL OK(.NOT. fe(2)%IsInitiated(), "target 2 is reset")
END BLOCK

! Test 3: Deallocate an unallocated vector does nothing
BLOCK
  TYPE(AbstractOneDimFEPointer_), ALLOCATABLE :: vec(:)
  CALL DEALLOCATE(vec)
  CALL OK(.NOT. ALLOCATED(vec), "unallocated vector stays unallocated")
END BLOCK

END PROGRAM main
