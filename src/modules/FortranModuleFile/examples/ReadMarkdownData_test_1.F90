!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Read a `!>` docblock with ReadMarkdownData
!
! The test writes a header comment, a blank line and a docblock that
! starts with `!>`. The MODULE statement follows the docblock directly,
! with no blank line.
!
! The tests check that:
!
! - every key of the front matter, the `author` key on the `!>` line
!   included, is in the front matter,
! - the text after the empty `!` line is in the content,
! - the line after the docblock is not consumed, so the MODULE
!   statement can still be read.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FortranModuleFile_Class, ONLY: FortranModuleFile_
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE MarkdownData_Class, ONLY: MarkdownData_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "ReadMarkdownData_test_1.txt"
CHARACTER(24), PARAMETER :: sample(9) = [CHARACTER(24) :: &
  & "! header", &
  & "", &
  & "!> author: Me", &
  & "! date: 2026-12-13", &
  & "! summary: Sample", &
  & "!", &
  & "!# Title", &
  & "! Body text.", &
  & "MODULE Foo"]

TYPE(FortranModuleFile_) :: obj
TYPE(MarkdownData_) :: md
TYPE(String) :: astr
INTEGER(I4B) :: lineLoc, numLineRead
LOGICAL(LGT) :: isFound

CALL e%SetQuietMode(math%yes)

CALL WriteSample(fname)
CALL obj%Initiate(filename=fname, status="OLD")
CALL obj%OPEN()
lineLoc = 0

CALL obj%ReadMarkdownData(md=md, lineLoc=lineLoc, numLineRead=numLineRead)

! Test 1: front matter
BLOCK
  astr = md%GetFrontmatter()
  CALL OK(INDEX(astr%chars(), "date: 2026-12-13") .GT. 0 .AND. &
          INDEX(astr%chars(), "summary: Sample") .GT. 0, &
          "front matter has date and summary")
  CALL OK(INDEX(astr%chars(), "author: Me") .GT. 0, &
          "front matter has the author of the !> line")
END BLOCK

! Test 2: content
BLOCK
  astr = md%GetContent()
  CALL OK(INDEX(astr%chars(), "# Title") .GT. 0 .AND. &
          INDEX(astr%chars(), "Body text.") .GT. 0, &
          "content has the title and the body")
END BLOCK

! Test 3: the MODULE statement after the docblock is not consumed
BLOCK
  CALL OK(lineLoc .EQ. 8, "lineLoc at the last docblock line")
  CALL obj%ReadModuleName(lineLoc=lineLoc, numLineRead=numLineRead, &
                          isFound=isFound)
  CALL OK(isFound .AND. obj%moduleName%chars() .EQ. "Foo", &
          "MODULE statement read after the docblock")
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
