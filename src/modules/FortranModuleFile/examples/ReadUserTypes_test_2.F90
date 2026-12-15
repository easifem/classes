!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Read a user type with a FINAL binding and preprocessor lines
!
! The test writes a module with one user type. The type has a FINAL
! binding and a binding between #ifdef and #endif, just before
! END TYPE. It reads the first line and then the user types.
!
! The tests check that:
!
! - the user type is read,
! - the reading ends at the END TYPE line, so every binding and the
!   `#endif` line are consumed.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FortranModuleFile_Class, ONLY: FortranModuleFile_
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "ReadUserTypes_test_2.txt"
CHARACTER(40), PARAMETER :: sample(13) = [CHARACTER(40) :: &
  & "MODULE Foo", &
  & "", &
  & "TYPE :: A_", &
  & "  INTEGER :: n", &
  & "  !! doc of n", &
  & "CONTAINS", &
  & "  FINAL :: obj_Final", &
  & "#ifdef USE_FOO", &
  & "  PROCEDURE :: Run => obj_Run", &
  & "  !! doc of Run", &
  & "#endif", &
  & "END TYPE A_", &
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

CALL obj%ReadUserTypes(lineLoc=lineLoc, numLineRead=numLineRead)

! Test 1: the user type is read
BLOCK
  isok = ALLOCATED(obj%userTypes)
  IF (isok) isok = SIZE(obj%userTypes) .EQ. 1
  IF (isok) isok = ASSOCIATED(obj%userTypes(1)%ptr)
  CALL OK(isok, "one user type, associated")
END BLOCK

! Test 2: the reading ends at END TYPE
BLOCK
  CALL OK(lineLoc .EQ. 12, "lineLoc at END TYPE")
  CALL obj%ReadFortranLine(aline=aline, lineLoc=lineLoc, &
                           numLineRead=numLineRead, isFound=isFound, &
                           readSingleLine=math%no)
  CALL OK(aline%chars() .EQ. "END MODULE Foo", "END MODULE is read next")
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
