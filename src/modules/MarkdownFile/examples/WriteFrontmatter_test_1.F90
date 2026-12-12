!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Write the frontmatter of a markdown file
!
! A MarkdownFile_ is opened for writing. WriteFrontmatter is called,
! the file is closed and its lines are read back.
!
! The tests check that:
!
! - a frontmatter without `---` is put between two `---` lines,
! - a frontmatter that starts with `---` is written as it is,
! - an empty frontmatter writes nothing.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: CHAR_LF
USE GlobalData, ONLY: I4B
USE MarkdownFile_Class, ONLY: MarkdownFile_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "WriteFrontmatter_test_1.md"
TYPE(MarkdownFile_) :: md
TYPE(String) :: val
CHARACTER(80) :: lines(10)
INTEGER(I4B) :: n

CALL e%SetQuietMode(math%yes)

! Test 1: frontmatter without separator gets one on both sides
BLOCK
  CALL md%Initiate(filename=filename, status="REPLACE", action="WRITE")
  CALL md%OPEN()
  val = "title: Mesh"
  CALL md%WriteFrontmatter(val=val)
  CALL md%DEALLOCATE()

  CALL ReadLines(filename, lines, n)
  CALL OK(n .EQ. 3, "no separator: three lines")
  CALL OK(lines(1) .EQ. "---", "no separator: opening line")
  CALL OK(lines(2) .EQ. "title: Mesh", "no separator: frontmatter")
  CALL OK(lines(3) .EQ. "---", "no separator: closing line")
END BLOCK

! Test 2: frontmatter that starts with --- is written as it is
BLOCK
  CALL md%Initiate(filename=filename, status="REPLACE", action="WRITE")
  CALL md%OPEN()
  val = "---"//CHAR_LF//"title: Mesh"//CHAR_LF//"---"
  CALL md%WriteFrontmatter(val=val)
  CALL md%DEALLOCATE()

  CALL ReadLines(filename, lines, n)
  CALL OK(n .EQ. 3, "with separator: three lines")
  CALL OK(lines(1) .EQ. "---", "with separator: opening line")
  CALL OK(lines(2) .EQ. "title: Mesh", "with separator: frontmatter")
  CALL OK(lines(3) .EQ. "---", "with separator: closing line")
END BLOCK

! Test 3: empty frontmatter writes nothing
BLOCK
  CALL md%Initiate(filename=filename, status="REPLACE", action="WRITE")
  CALL md%OPEN()
  val = ""
  CALL md%WriteFrontmatter(val=val)
  CALL md%DEALLOCATE()

  CALL ReadLines(filename, lines, n)
  CALL OK(n .EQ. 0, "empty: no lines")
END BLOCK

CONTAINS

! Reads all lines of the file, then deletes the file
SUBROUTINE ReadLines(fname, buf, nline)
  CHARACTER(*), INTENT(IN) :: fname
  CHARACTER(80), INTENT(OUT) :: buf(:)
  INTEGER(I4B), INTENT(OUT) :: nline
  CHARACTER(80) :: line, msg
  INTEGER(I4B) :: iunit, ios

  buf = ""
  nline = 0
  OPEN (NEWUNIT=iunit, FILE=fname, STATUS="OLD", ACTION="READ")
  readLoop: DO
    READ (iunit, "(A)", IOSTAT=ios, IOMSG=msg) line
    IF (ios .NE. 0) EXIT readLoop
    nline = nline + 1
    IF (nline .LE. SIZE(buf)) buf(nline) = line
  END DO readLoop
  CLOSE (iunit, STATUS="DELETE")
END SUBROUTINE ReadLines

END PROGRAM main
