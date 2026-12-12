!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Deallocate a list of constant Dirichlet conditions
!
! ConstDirichletBCDeallocate has two versions: one for an allocatable
! array of ConstDirichletBC_ and one for an allocatable array of
! ConstDirichletBCPointer_.
!
! The tests check that:
!
! - an array of ConstDirichletBC_ is deallocated,
! - an array of ConstDirichletBCPointer_ is deallocated, also when some
!   of its pointers are not associated,
! - an array that is not allocated is left as it is.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ConstDirichletBC_Class, ONLY: ConstDirichletBC_
USE ConstDirichletBC_Class, ONLY: ConstDirichletBCDeallocate
USE ConstDirichletBC_Class, ONLY: ConstDirichletBCPointer_
USE ExceptionHandler_Class, ONLY: e
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(ConstDirichletBC_), ALLOCATABLE :: bcvec(:)
TYPE(ConstDirichletBCPointer_), ALLOCATABLE :: ptrvec(:)

CALL e%SetQuietMode(math%yes)

! Test 1: array of ConstDirichletBC_
BLOCK
  ALLOCATE (bcvec(3))
  CALL ConstDirichletBCDeallocate(bcvec)
  CALL OK(.NOT. ALLOCATED(bcvec), "array of ConstDirichletBC_")
END BLOCK

! Test 2: array of ConstDirichletBCPointer_, one pointer not associated
BLOCK
  ALLOCATE (ptrvec(3))
  ALLOCATE (ConstDirichletBC_ :: ptrvec(1)%ptr)
  ALLOCATE (ConstDirichletBC_ :: ptrvec(3)%ptr)
  CALL ConstDirichletBCDeallocate(ptrvec)
  CALL OK(.NOT. ALLOCATED(ptrvec), "array of ConstDirichletBCPointer_")
END BLOCK

! Test 3: arrays that are not allocated
BLOCK
  CALL ConstDirichletBCDeallocate(bcvec)
  CALL ConstDirichletBCDeallocate(ptrvec)
  CALL OK(.NOT. ALLOCATED(bcvec) .AND. .NOT. ALLOCATED(ptrvec), &
          "arrays not allocated")
END BLOCK

END PROGRAM main
