!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Get a pointer to one entry of a list of Nitsche conditions
!
! A list of three NitscheBCPointer_ points to three NitscheBC_
! objects. The objects need not be initiated for this test.
!
! The tests check that:
!
! - bcNo = 1 and bcNo = 2 give the first and the second condition,
! - without bcNo the routine gives the last condition.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE NitscheBC_Class, ONLY: GetNitscheBCPointer
USE NitscheBC_Class, ONLY: NitscheBC_
USE NitscheBC_Class, ONLY: NitscheBCPointer_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(NitscheBC_), TARGET :: bc1, bc2, bc3
TYPE(NitscheBCPointer_) :: bcvec(3)
CLASS(NitscheBC_), POINTER :: ptr

CALL e%SetQuietMode(math%yes)

bcvec(1)%ptr => bc1
bcvec(2)%ptr => bc2
bcvec(3)%ptr => bc3

! Test 1: bcNo selects the entry
BLOCK
  ptr => GetNitscheBCPointer(bc=bcvec, bcNo=1_I4B)
  CALL OK(ASSOCIATED(ptr, bc1), "bcNo = 1")
  ptr => GetNitscheBCPointer(bc=bcvec, bcNo=2_I4B)
  CALL OK(ASSOCIATED(ptr, bc2), "bcNo = 2")
END BLOCK

! Test 2: without bcNo the last entry is returned
BLOCK
  ptr => GetNitscheBCPointer(bc=bcvec)
  CALL OK(ASSOCIATED(ptr, bc3), "default bcNo is the last entry")
END BLOCK

ptr => NULL()
END PROGRAM main
