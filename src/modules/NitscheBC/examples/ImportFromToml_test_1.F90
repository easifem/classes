!> author: Vikas Sharma, Ph. D.
! date: 2026-12-11
! summary: The face list of a Nitsche BC is ready after the import
!
! Imports the array `nitscheBC` with two entries: the bottom edge (two
! faces) and the right edge (one face) of square_3x2.h5. This is issue
! #722.
!
! The tests check that, right after the import:
!
! - there are two conditions,
! - IsElemToFaceInitiated is true for each condition,
! - GetTotalElemToFace gives two faces and one face,
! - GetElemToFace gives a valid cell and face.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE NitscheBC_Class, ONLY: NitscheBCDeallocate
USE NitscheBC_Class, ONLY: NitscheBCImportFromToml
USE NitscheBC_Class, ONLY: NitscheBCPointer_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFileName = "ImportFromToml_test_1.toml"
INTEGER(I4B), PARAMETER :: totalFace(2) = [2, 1]
TYPE(FEDomain_) :: dom
TYPE(NitscheBCPointer_), ALLOCATABLE :: nbc(:)

CALL e%SetQuietMode(math%yes)
CALL dom%ImportFromToml(filename=tomlFileName, tomlName="domain")
CALL NitscheBCImportFromToml(obj=nbc, dom=dom, tomlName="nitscheBC", &
                             filename=tomlFileName)

! Test 1: two conditions
CALL OK(SIZE(nbc) .EQ. 2, "two conditions imported")

! Test 2: the face list of each condition is ready
BLOCK
  INTEGER(I4B) :: ii, jj, iel, iface
  LOGICAL(LGT) :: isok

  DO ii = 1, SIZE(nbc)
    CALL OK(nbc(ii)%ptr%IsElemToFaceInitiated(), "IsElemToFaceInitiated")
    CALL OK(nbc(ii)%ptr%GetTotalElemToFace() .EQ. totalFace(ii), &
            "GetTotalElemToFace")

    isok = nbc(ii)%ptr%GetTotalElemToFace() .GT. 0
    DO jj = 1, nbc(ii)%ptr%GetTotalElemToFace()
      CALL nbc(ii)%ptr%GetElemToFace(indx=jj, localCellNumber=iel, &
                                     localFaceNumber=iface)
      isok = isok .AND. iel .GE. 1 .AND. iel .LE. 2 &
             .AND. iface .GE. 1 .AND. iface .LE. 4
    END DO
    CALL OK(isok, "GetElemToFace")
  END DO
END BLOCK

CALL NitscheBCDeallocate(nbc)
CALL dom%DEALLOCATE()
END PROGRAM main
