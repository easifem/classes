!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Deallocate a list of Neumann boundary conditions
!
! NeumannBCDeallocate has two versions: one for an allocatable array of
! NeumannBC_ and one for an allocatable array of NeumannBCPointer_.
! The pointer version deallocates the data of each target and nullifies
! the pointer, but does not free the target. So this test points to
! local targets instead of allocating them.
!
! The tests check that:
!
! - an array of NeumannBC_ is deallocated,
! - an array of NeumannBCPointer_ is deallocated, also when some of its
!   pointers are not associated,
! - an array that is not allocated is left as it is.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE NeumannBC_Class, ONLY: NeumannBC_
USE NeumannBC_Class, ONLY: NeumannBCDeallocate
USE NeumannBC_Class, ONLY: NeumannBCPointer_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(NeumannBC_), ALLOCATABLE :: bcvec(:)
TYPE(NeumannBCPointer_), ALLOCATABLE :: ptrvec(:)
TYPE(NeumannBC_), TARGET :: bc1, bc3

CALL e%SetQuietMode(math%yes)

! Test 1: array of NeumannBC_
BLOCK
  ALLOCATE (bcvec(3))
  CALL NeumannBCDeallocate(bcvec)
  CALL OK(.NOT. ALLOCATED(bcvec), "array of NeumannBC_")
END BLOCK

! Test 2: array of NeumannBCPointer_, one pointer not associated
BLOCK
  ALLOCATE (ptrvec(3))
  ptrvec(1)%ptr => bc1
  ptrvec(3)%ptr => bc3
  CALL NeumannBCDeallocate(ptrvec)
  CALL OK(.NOT. ALLOCATED(ptrvec), "array of NeumannBCPointer_")
END BLOCK

! Test 3: arrays that are not allocated
BLOCK
  CALL NeumannBCDeallocate(bcvec)
  CALL NeumannBCDeallocate(ptrvec)
  CALL OK(.NOT. ALLOCATED(bcvec) .AND. .NOT. ALLOCATED(ptrvec), &
          "arrays not allocated")
END BLOCK

END PROGRAM main
