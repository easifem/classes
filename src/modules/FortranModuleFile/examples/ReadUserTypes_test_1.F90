!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Read all user types of a module with ReadUserTypes
!
! The test writes a module with two user types: `A_`, with a docblock,
! a component and a binding, and `B_`, which extends `A_` and has one
! component. It reads the first two lines and then the user types.
!
! The tests check that:
!
! - userTypes has two entries, both associated,
! - the names are `A_` and `B_`, in that order.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FortranModuleFile_Class, ONLY: FortranModuleFile_
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "ReadUserTypes_test_1.txt"
CHARACTER(40), PARAMETER :: sample(20) = [CHARACTER(40) :: &
  & "MODULE Foo", &
  & "IMPLICIT NONE", &
  & "", &
  & "!> author: Me", &
  & "! summary: Type A", &
  & "", &
  & "TYPE :: A_", &
  & "  INTEGER :: n", &
  & "  !! doc of n", &
  & "CONTAINS", &
  & "  PROCEDURE :: Run => obj_Run", &
  & "  !! doc of Run", &
  & "END TYPE A_", &
  & "", &
  & "TYPE, EXTENDS(A_) :: B_", &
  & "  REAL :: x", &
  & "  !! doc of x", &
  & "END TYPE B_", &
  & "", &
  & "END MODULE Foo"]

TYPE(FortranModuleFile_) :: obj
TYPE(String) :: aline
INTEGER(I4B) :: lineLoc, numLineRead
LOGICAL(LGT) :: isFound, isok

CALL e%SetQuietMode(math%yes)

CALL WriteSample(fname)
CALL obj%Initiate(filename=fname, status="OLD")
CALL obj%OPEN()
lineLoc = 0
CALL obj%ReadFortranLine(aline=aline, lineLoc=lineLoc, &
                         numLineRead=numLineRead, isFound=isFound, &
                         readSingleLine=math%no)
CALL obj%ReadFortranLine(aline=aline, lineLoc=lineLoc, &
                         numLineRead=numLineRead, isFound=isFound, &
                         readSingleLine=math%no)

CALL obj%ReadUserTypes(lineLoc=lineLoc, numLineRead=numLineRead)

! Test 1: two user types
BLOCK
  isok = ALLOCATED(obj%userTypes)
  IF (isok) isok = SIZE(obj%userTypes) .EQ. 2
  IF (isok) isok = ASSOCIATED(obj%userTypes(1)%ptr) .AND. &
                   ASSOCIATED(obj%userTypes(2)%ptr)
  CALL OK(isok, "two user types, both associated")
END BLOCK

! Test 2: the names
BLOCK
  IF (isok) THEN
    aline = obj%userTypes(1)%ptr%GetName()
    isok = aline%chars() .EQ. "A_"
    aline = obj%userTypes(2)%ptr%GetName()
    isok = isok .AND. aline%chars() .EQ. "B_"
  END IF
  CALL OK(isok, "names are A_ and B_")
END BLOCK

CALL obj%DEALLOCATE(delete=math%yes)

CONTAINS

!----------------------------------------------------------------------------
!                                                                WriteSample
!----------------------------------------------------------------------------

! Write the sample lines to a text file
SUBROUTINE WriteSample(filename)
  CHARACTER(*), INTENT(IN) :: filename
  INTEGER(I4B) :: iunit, ii

  OPEN (newunit=iunit, file=filename, status="replace", action="write")
  DO ii = 1, SIZE(sample)
    WRITE (iunit, "(A)") TRIM(sample(ii))
  END DO
  CLOSE (iunit)
END SUBROUTINE WriteSample

END PROGRAM main
