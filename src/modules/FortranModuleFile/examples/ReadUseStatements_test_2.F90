!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Forms of the USE statement and the end of ReadUseStatements
!
! The test writes USE statements in several forms: with INTRINSIC, with
! a lower-case `only:`, with a continuation line and between #ifdef and
! #endif. A docblock and a user type follow them, with no IMPLICIT or
! PRIVATE statement. The last line of the file is END MODULE.
!
! The tests check that:
!
! - only the module names are listed, with a line feed between them,
! - the user type and its docblock are left unread,
! - the routine returns at END MODULE and at the end of the file.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FortranModuleFile_Class, ONLY: FortranModuleFile_
USE GlobalData, ONLY: CHAR_LF
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "ReadUseStatements_test_2.txt"
CHARACTER(48), PARAMETER :: sample(12) = [CHARACTER(48) :: &
  & "USE, INTRINSIC :: ISO_FORTRAN_ENV, ONLY: INT8", &
  & "USE A_Class, only: x", &
  & "USE B_Class, ONLY: &", &
  & "  y", &
  & "#ifdef USE_FOO", &
  & "USE C_Class ! a comment", &
  & "#endif", &
  & "!> author: Me", &
  & "TYPE, EXTENDS(A_) :: Foo_", &
  & "END TYPE Foo_", &
  & "USE D_Class", &
  & "END MODULE Foo"]

TYPE(FortranModuleFile_) :: obj
TYPE(String) :: aline
INTEGER(I4B) :: lineLoc, numLineRead
LOGICAL(LGT) :: isFound

CALL e%SetQuietMode(math%yes)

CALL WriteSample(fname)
CALL obj%Initiate(filename=fname, status="OLD")
CALL obj%OPEN()
lineLoc = 0

CALL obj%ReadUseStatements(lineLoc=lineLoc, numLineRead=numLineRead)

! Test 1: the module names
BLOCK
  CALL OK(obj%moduleUsed%chars() .EQ. "ISO_FORTRAN_ENV"//CHAR_LF// &
          "A_Class"//CHAR_LF//"B_Class"//CHAR_LF//"C_Class", &
          "only the module names are listed")
END BLOCK

! Test 2: the docblock and the user type are left unread
BLOCK
  CALL OK(lineLoc .EQ. 7 .AND. numLineRead .EQ. 7, &
          "lineLoc and numLineRead at the last USE part line")
  CALL obj%ReadFortranLine(aline=aline, lineLoc=lineLoc, &
                           numLineRead=numLineRead, isFound=isFound, &
                           readSingleLine=math%yes)
  CALL OK(aline%chars() .EQ. "!> author: Me", "docblock is read next")
  CALL obj%ReadFortranLine(aline=aline, lineLoc=lineLoc, &
                           numLineRead=numLineRead, isFound=isFound, &
                           readSingleLine=math%no)
  CALL OK(aline%chars() .EQ. "TYPE, EXTENDS(A_) :: Foo_", &
          "user type is read next")
END BLOCK

! Test 3: stop at END MODULE
BLOCK
  CALL obj%ReadFortranLine(aline=aline, lineLoc=lineLoc, &
                           numLineRead=numLineRead, isFound=isFound, &
                           readSingleLine=math%no)
  CALL obj%ReadUseStatements(lineLoc=lineLoc, numLineRead=numLineRead)
  CALL OK(lineLoc .EQ. 11 .AND. numLineRead .EQ. 1, &
          "END MODULE: lineLoc and numLineRead")
  CALL obj%ReadFortranLine(aline=aline, lineLoc=lineLoc, &
                           numLineRead=numLineRead, isFound=isFound, &
                           readSingleLine=math%no)
  CALL OK(aline%chars() .EQ. "END MODULE Foo", "END MODULE is read next")
END BLOCK

! Test 4: the routine returns at the end of the file
BLOCK
  CALL obj%ReadUseStatements(lineLoc=lineLoc, numLineRead=numLineRead)
  CALL OK(obj%isEOF(), "end of file: the routine returns")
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
