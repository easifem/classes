!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Deallocate a list of Dirichlet boundary conditions
!
! DirichletBCDeallocate has two versions: one for an allocatable array
! of DirichletBC_ and one for an allocatable array of
! DirichletBCPointer_.
!
! The tests check that:
!
! - an array of DirichletBC_ is deallocated,
! - an array of DirichletBCPointer_ is deallocated, also when some of its
!   pointers are not associated,
! - an array that is not allocated is left as it is.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE DirichletBC_Class, ONLY: DirichletBC_
USE DirichletBC_Class, ONLY: DirichletBCDeallocate
USE DirichletBC_Class, ONLY: DirichletBCPointer_
USE ExceptionHandler_Class, ONLY: e
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(DirichletBC_), ALLOCATABLE :: bcvec(:)
TYPE(DirichletBCPointer_), ALLOCATABLE :: ptrvec(:)

CALL e%SetQuietMode(math%yes)

! Test 1: array of DirichletBC_
BLOCK
  ALLOCATE (bcvec(3))
  CALL DirichletBCDeallocate(bcvec)
  CALL OK(.NOT. ALLOCATED(bcvec), "array of DirichletBC_")
END BLOCK

! Test 2: array of DirichletBCPointer_, one pointer not associated
BLOCK
  ALLOCATE (ptrvec(3))
  ALLOCATE (DirichletBC_ :: ptrvec(1)%ptr)
  ALLOCATE (DirichletBC_ :: ptrvec(3)%ptr)
  CALL DirichletBCDeallocate(ptrvec)
  CALL OK(.NOT. ALLOCATED(ptrvec), "array of DirichletBCPointer_")
END BLOCK

! Test 3: arrays that are not allocated
BLOCK
  CALL DirichletBCDeallocate(bcvec)
  CALL DirichletBCDeallocate(ptrvec)
  CALL OK(.NOT. ALLOCATED(bcvec) .AND. .NOT. ALLOCATED(ptrvec), &
          "arrays not allocated")
END BLOCK

END PROGRAM main
