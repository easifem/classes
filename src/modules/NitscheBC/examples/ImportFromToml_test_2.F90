!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: Import a list of Nitsche conditions into an allocated list
!
! The input is the array `nitscheBC` of ImportFromToml_test_1.toml. It has
! two entries, on the bottom and the right edge of square_3x2.h5.
!
! The tests check that:
!
! - a missing array leaves an allocated list as it is,
! - the array is read into a list that is allocated, also when one of its
!   entries is already associated: the target is reused, and the list of
!   the boundary faces is set,
! - NitscheBCDeallocate frees the list and its targets.
!
! The import prints its array with printToml.
! Run the test with a leak checker to check the last point fully.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: DFP
USE NitscheBC_Class, ONLY: NitscheBC_
USE NitscheBC_Class, ONLY: NitscheBCDeallocate
USE NitscheBC_Class, ONLY: NitscheBCImportFromToml
USE NitscheBC_Class, ONLY: NitscheBCPointer_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFileName = "ImportFromToml_test_1.toml"
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(FEDomain_), TARGET :: dom
TYPE(NitscheBCPointer_), ALLOCATABLE :: nbc(:)
CLASS(NitscheBC_), POINTER :: old

CALL e%SetQuietMode(math%yes)
CALL dom%ImportFromToml(filename=tomlFileName, tomlName="domain")

BLOCK
  ALLOCATE (nbc(2))
  ALLOCATE (NitscheBC_ :: nbc(2)%ptr)
  old => nbc(2)%ptr

  CALL NitscheBCImportFromToml(obj=nbc, dom=dom, tomlName="missing", &
                               filename=tomlFileName)
  CALL OK(SIZE(nbc) .EQ. 2 .AND. .NOT. ASSOCIATED(nbc(1)%ptr) &
          .AND. ASSOCIATED(nbc(2)%ptr, old), "missing array")

  CALL NitscheBCImportFromToml( &
    obj=nbc, dom=dom, tomlName="nitscheBC", filename=tomlFileName, &
    printToml=math%yes)
  CALL OK(ASSOCIATED(nbc(2)%ptr, old), "target is reused")
  CALL OK(HasValue(1, 5.0_DFP) .AND. HasValue(2, 2.0_DFP), &
          "values")
  CALL OK(nbc(1)%ptr%GetTotalElemToFace() .EQ. 2 .AND. &
          nbc(2)%ptr%GetTotalElemToFace() .EQ. 1, "faces")

  CALL NitscheBCDeallocate(nbc)
  CALL OK(.NOT. ALLOCATED(nbc), "deallocated")
END BLOCK

old => NULL()
CALL dom%DEALLOCATE()

CONTAINS

!----------------------------------------------------------------------------
!                                                                   HasValue
!----------------------------------------------------------------------------

! True if entry ii of nbc has the constant value given in the toml file
FUNCTION HasValue(ii, val) RESULT(ans)
  INTEGER, INTENT(IN) :: ii
  REAL(DFP), INTENT(IN) :: val
  LOGICAL :: ans

  ans = ABS(nbc(ii)%ptr%GetConstantNodalValue() - val) .LT. tol
END FUNCTION HasValue

END PROGRAM main
