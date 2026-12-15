!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Read the one-line docblock of a procedure
!
! The test writes a module with two interface blocks. Each has a
! docblock of one line. The first docblock is directly above its block,
! and the second one is above a blank line.
!
! GenerateMarkdownDocs writes the docblock of a procedure to a markdown
! file. The tests check that each file has the summary of its procedure.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FortranModuleFile_Class, ONLY: FortranModuleFile_
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "ReadProcedures_test_3.txt"
CHARACTER(48), PARAMETER :: sample(16) = [CHARACTER(48) :: &
  & "MODULE Foo", &
  & "", &
  & "!> summary: First one-line doc", &
  & "INTERFACE", &
  & "  MODULE SUBROUTINE ReadProcedures3A(x)", &
  & "    INTEGER(I4B), INTENT(IN) :: x", &
  & "  END SUBROUTINE ReadProcedures3A", &
  & "END INTERFACE", &
  & "", &
  & "!> summary: Second one-line doc", &
  & "", &
  & "INTERFACE", &
  & "  MODULE SUBROUTINE ReadProcedures3B(x)", &
  & "    INTEGER(I4B), INTENT(IN) :: x", &
  & "  END SUBROUTINE ReadProcedures3B", &
  & "END INTERFACE"]

TYPE(FortranModuleFile_) :: obj
INTEGER(I4B) :: lineLoc, numLineRead, ii
LOGICAL(LGT) :: isok

CALL e%SetQuietMode(math%yes)

CALL WriteSample(fname)
CALL obj%Initiate(filename=fname, status="OLD")
CALL obj%OPEN()
lineLoc = 0
CALL obj%ReadProcedures(lineLoc=lineLoc, numLineRead=numLineRead)

! Test 1: both procedures are read
BLOCK
  isok = SIZE(obj%procs) .EQ. 2
  CALL OK(isok, "two procedures")
  CALL OK(lineLoc .EQ. 16, "the reading ends at the last END INTERFACE")
END BLOCK

DO ii = 1, SIZE(obj%procs)
  CALL obj%procs(ii)%ptr%GenerateMarkdownDocs()
END DO

! Test 2: docblock directly above the interface block
BLOCK
  isok = FileHasText("ReadProcedures3A.md", "First one-line doc")
  CALL OK(isok, "docblock directly above the block")
END BLOCK

! Test 3: blank line between the docblock and the interface block
BLOCK
  isok = FileHasText("ReadProcedures3B.md", "Second one-line doc")
  CALL OK(isok, "blank line between the docblock and the block")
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
