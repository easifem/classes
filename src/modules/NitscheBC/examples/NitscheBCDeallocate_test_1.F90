!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Deallocate a list of Nitsche boundary conditions
!
! NitscheBCDeallocate has three versions: one for a single NitscheBC_,
! one for an allocatable array of NitscheBC_ and one for an
! allocatable array of NitscheBCPointer_.
!
! The tests check that:
!
! - a single condition is deallocated,
! - an array of NitscheBC_ is deallocated,
! - an array of NitscheBCPointer_ is deallocated, also when some of its
!   pointers are not associated,
! - an array that is not allocated is left as it is.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE NitscheBC_Class, ONLY: NitscheBC_
USE NitscheBC_Class, ONLY: NitscheBCDeallocate
USE NitscheBC_Class, ONLY: NitscheBCPointer_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(NitscheBC_), ALLOCATABLE :: bcvec(:)
TYPE(NitscheBCPointer_), ALLOCATABLE :: ptrvec(:)

CALL e%SetQuietMode(math%yes)

! Test 1: a single condition
BLOCK
  TYPE(NitscheBC_) :: bc
  CALL NitscheBCDeallocate(bc)
  CALL OK(.NOT. bc%IsInitiated() .AND. bc%GetMaxCellEntity() .EQ. 0, &
          "single NitscheBC_")
END BLOCK

! Test 2: array of NitscheBC_
BLOCK
  ALLOCATE (bcvec(3))
  CALL NitscheBCDeallocate(bcvec)
  CALL OK(.NOT. ALLOCATED(bcvec), "array of NitscheBC_")
END BLOCK

! Test 3: array of NitscheBCPointer_, one pointer not associated
BLOCK
  ALLOCATE (ptrvec(3))
  ALLOCATE (NitscheBC_ :: ptrvec(1)%ptr)
  ALLOCATE (NitscheBC_ :: ptrvec(3)%ptr)
  CALL NitscheBCDeallocate(ptrvec)
  CALL OK(.NOT. ALLOCATED(ptrvec), "array of NitscheBCPointer_")
END BLOCK

! Test 4: arrays that are not allocated
BLOCK
  CALL NitscheBCDeallocate(bcvec)
  CALL NitscheBCDeallocate(ptrvec)
  CALL OK(.NOT. ALLOCATED(bcvec) .AND. .NOT. ALLOCATED(ptrvec), &
          "arrays not allocated")
END BLOCK

END PROGRAM main
