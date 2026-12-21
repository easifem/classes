!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Deallocate a list of constant Neumann conditions
!
! ConstNeumannBCDeallocate has two versions: one for an allocatable
! array of ConstNeumannBC_ and one for an allocatable array of
! ConstNeumannBCPointer_. The pointer version frees the targets, so
! they are allocated here.
!
! The tests check that:
!
! - an array of ConstNeumannBC_ is deallocated,
! - an array of ConstNeumannBCPointer_ is deallocated, also when some of
!   its pointers are not associated,
! - an array that is not allocated is left as it is.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ConstNeumannBC_Class, ONLY: ConstNeumannBC_
USE ConstNeumannBC_Class, ONLY: ConstNeumannBCDeallocate
USE ConstNeumannBC_Class, ONLY: ConstNeumannBCPointer_
USE ExceptionHandler_Class, ONLY: e
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(ConstNeumannBC_), ALLOCATABLE :: bcvec(:)
TYPE(ConstNeumannBCPointer_), ALLOCATABLE :: ptrvec(:)

CALL e%SetQuietMode(math%yes)

! Test 1: array of ConstNeumannBC_
BLOCK
  ALLOCATE (bcvec(3))
  CALL ConstNeumannBCDeallocate(bcvec)
  CALL OK(.NOT. ALLOCATED(bcvec), "array of ConstNeumannBC_")
END BLOCK

! Test 2: array of ConstNeumannBCPointer_, one pointer not associated
BLOCK
  ALLOCATE (ptrvec(3))
  ALLOCATE (ConstNeumannBC_ :: ptrvec(1)%ptr)
  ALLOCATE (ConstNeumannBC_ :: ptrvec(3)%ptr)
  CALL ConstNeumannBCDeallocate(ptrvec)
  CALL OK(.NOT. ALLOCATED(ptrvec), "array of ConstNeumannBCPointer_")
END BLOCK

! Test 3: arrays that are not allocated
BLOCK
  CALL ConstNeumannBCDeallocate(bcvec)
  CALL ConstNeumannBCDeallocate(ptrvec)
  CALL OK(.NOT. ALLOCATED(bcvec) .AND. .NOT. ALLOCATED(ptrvec), &
          "arrays not allocated")
END BLOCK

END PROGRAM main
