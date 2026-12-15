!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Read the one-line docblock of a user type
!
! The test writes a module with two user types. Each has a docblock of
! one line. The first docblock is directly above its type, and the
! second one is above a blank line.
!
! GenerateMarkdownDocs writes the docblock of a type to a markdown
! file. The tests check that each file has the summary of its type.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FortranModuleFile_Class, ONLY: FortranModuleFile_
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "ReadUserTypes_test_4.txt"
CHARACTER(40), PARAMETER :: sample(12) = [CHARACTER(40) :: &
  & "MODULE Foo", &
  & "", &
  & "!> summary: First one-line doc", &
  & "TYPE :: ReadUserTypes4A_", &
  & "  INTEGER :: n", &
  & "END TYPE ReadUserTypes4A_", &
  & "", &
  & "!> summary: Second one-line doc", &
  & "", &
  & "TYPE :: ReadUserTypes4B_", &
  & "  INTEGER :: n", &
  & "END TYPE ReadUserTypes4B_"]

TYPE(FortranModuleFile_) :: obj
INTEGER(I4B) :: lineLoc, numLineRead, ii
LOGICAL(LGT) :: isok

CALL e%SetQuietMode(math%yes)

CALL WriteSample(fname)
CALL obj%Initiate(filename=fname, status="OLD")
CALL obj%OPEN()
lineLoc = 0
CALL obj%ReadUserTypes(lineLoc=lineLoc, numLineRead=numLineRead)

! Test 1: both types are read
BLOCK
  isok = SIZE(obj%userTypes) .EQ. 2
  CALL OK(isok, "two user types")
  CALL OK(lineLoc .EQ. 12, "the reading ends at the last END TYPE")
END BLOCK

DO ii = 1, SIZE(obj%userTypes)
  CALL obj%userTypes(ii)%ptr%GenerateMarkdownDocs()
END DO

! Test 2: docblock directly above the type
BLOCK
  isok = FileHasText("ReadUserTypes4A_.md", "First one-line doc")
  CALL OK(isok, "docblock directly above the type")
END BLOCK

! Test 3: blank line between the docblock and the type
BLOCK
  isok = FileHasText("ReadUserTypes4B_.md", "Second one-line doc")
  CALL OK(isok, "blank line between the docblock and the type")
END BLOCK

CALL obj%DEALLOCATE(delete=math%yes)

CONTAINS

!----------------------------------------------------------------------------
!                                                                FileHasText
!----------------------------------------------------------------------------

! Returns .TRUE. if a line of the file has the text; deletes the file
FUNCTION FileHasText(filename, text) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: filename, text
  LOGICAL(LGT) :: ans
  CHARACTER(256) :: line, iomsg
  INTEGER(I4B) :: iunit, iostat

  ans = .FALSE.
  OPEN (newunit=iunit, file=filename, status="old", action="readwrite", &
        iostat=iostat, iomsg=iomsg)
  IF (iostat .NE. 0) RETURN

  readLoop: DO
    READ (iunit, "(A)", iostat=iostat, iomsg=iomsg) line
    IF (iostat .NE. 0) EXIT readLoop
    IF (INDEX(line, text) .GT. 0) ans = .TRUE.
  END DO readLoop

  CLOSE (iunit, status="delete")
END FUNCTION FileHasText

!----------------------------------------------------------------------------
!                                                                WriteSample
!----------------------------------------------------------------------------

! Write the sample lines to a text file
SUBROUTINE WriteSample(filename)
  CHARACTER(*), INTENT(IN) :: filename
  INTEGER(I4B) :: iunit, jj

  OPEN (newunit=iunit, file=filename, status="replace", action="write")
  DO jj = 1, SIZE(sample)
    WRITE (iunit, "(A)") TRIM(sample(jj))
  END DO
  CLOSE (iunit)
END SUBROUTINE WriteSample

END PROGRAM main
