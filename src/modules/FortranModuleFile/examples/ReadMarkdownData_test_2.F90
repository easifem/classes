!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Read long and content-free `!>` docblocks with ReadMarkdownData
!
! The test writes two docblocks. The first one has no empty `!` line, so
! it has a front matter and no content. A MODULE statement follows it
! directly. The second one has comment lines of 300 characters, both in
! the front matter and in the content.
!
! The tests check that:
!
! - the MODULE statement after the front matter is not consumed, and
!   lineLoc and numLineRead do not count it,
! - the content is empty when the docblock has no empty `!` line,
! - comment lines longer than 160 characters are read completely.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FortranModuleFile_Class, ONLY: FortranModuleFile_
USE GlobalData, ONLY: CHAR_LF
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE MarkdownData_Class, ONLY: MarkdownData_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "ReadMarkdownData_test_2.txt"
CHARACTER(*), PARAMETER :: longFront = "summary: "//REPEAT("s", 289)
CHARACTER(*), PARAMETER :: longContent = REPEAT("c", 298)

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

! Test 1: the front matter ends at the MODULE statement
BLOCK
  CALL obj%ReadMarkdownData(md=md, lineLoc=lineLoc, numLineRead=numLineRead)
  astr = md%GetFrontmatter()
  CALL OK(astr%start_with(prefix="author: Me"//CHAR_LF//"summary: Short"), &
          "no content: front matter")
  astr = md%GetContent()
  CALL OK(astr%LEN_TRIM() .EQ. 0, "no content: content is empty")
  CALL OK(lineLoc .EQ. 2 .AND. numLineRead .EQ. 2, &
          "no content: lineLoc and numLineRead")
  CALL obj%ReadModuleName(lineLoc=lineLoc, numLineRead=numLineRead, &
                          isFound=isFound)
  CALL OK(isFound .AND. obj%moduleName%chars() .EQ. "Foo", &
          "no content: MODULE statement is read next")
END BLOCK

! Test 2: long comment lines
BLOCK
  CALL obj%ReadMarkdownData(md=md, lineLoc=lineLoc, numLineRead=numLineRead)
  astr = md%GetFrontmatter()
  CALL OK(INDEX(astr%chars(), longFront) .GT. 0, "long front matter line")
  astr = md%GetContent()
  CALL OK(INDEX(astr%chars(), longContent) .GT. 0, "long content line")
  CALL OK(lineLoc .EQ. 7, "long lines: lineLoc at the last docblock line")
END BLOCK

CALL obj%DEALLOCATE(delete=math%yes)

CONTAINS

!----------------------------------------------------------------------------
!                                                                WriteSample
!----------------------------------------------------------------------------

! Write the sample lines to a text file
SUBROUTINE WriteSample(filename)
  CHARACTER(*), INTENT(IN) :: filename
  INTEGER(I4B) :: iunit

  OPEN (newunit=iunit, file=filename, status="replace", action="write")
  WRITE (iunit, "(A)") "!> author: Me"
  WRITE (iunit, "(A)") "! summary: Short"
  WRITE (iunit, "(A)") "MODULE Foo"
  WRITE (iunit, "(A)") "!> author: Me"
  WRITE (iunit, "(A)") "! "//longFront
  WRITE (iunit, "(A)") "!"
  WRITE (iunit, "(A)") "! "//longContent
  WRITE (iunit, "(A)") "IMPLICIT NONE"
  CLOSE (iunit)
END SUBROUTINE WriteSample

END PROGRAM main
