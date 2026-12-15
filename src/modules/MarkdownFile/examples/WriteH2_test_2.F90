!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Write headings, code blocks and lists one after the other
!
! Headings and code fences have an empty line around them. The tests
! read the lines of the file with their lengths, and check that:
!
! - two headings have one empty line between them,
! - a heading and a code block have one empty line between them,
! - a heading after a list still has an empty line before it,
! - the separator lines hold no blanks,
! - a second file opened with the same object starts afresh.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE MarkdownFile_Class, ONLY: MarkdownFile_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "WriteH2_test_2.md"
TYPE(MarkdownFile_) :: md
TYPE(String) :: title, sub, item
CHARACTER(80) :: lines(20)
INTEGER(I4B) :: lengths(20), n

CALL e%SetQuietMode(math%yes)

title = "Mesh"
sub = "Fields"
item = "nsd"

! Test 1: one empty line between two headings
BLOCK
  CALL md%Initiate(filename=filename, status="REPLACE", action="WRITE")
  CALL md%OPEN()
  CALL md%WriteH1(val=title)
  CALL md%WriteH2(val=sub)
  CALL md%DEALLOCATE()

  CALL ReadLines()
  CALL OK(n .EQ. 5, "two headings: five lines")
  CALL OK(lines(2) .EQ. "# Mesh", "two headings: h1")
  CALL OK(lines(4) .EQ. "## Fields", "two headings: h2")
  CALL OK(ALL(lengths(1:5:2) .EQ. 0), "two headings: empty lines")
END BLOCK

! Test 2: one empty line around a code block and before a heading that
! follows a list
BLOCK
  CALL md%Initiate(filename=filename, status="REPLACE", action="WRITE")
  CALL md%OPEN()
  CALL md%WriteH2(val=sub)
  CALL md%StartCodeFence(lang="fortran")
  CALL md%WRITE(val="x = 1")
  CALL md%EndCodeFence()
  CALL md%WriteH2(val=sub)
  CALL md%WriteList(val=item)
  CALL md%WriteH2(val=sub)
  CALL md%DEALLOCATE()

  CALL ReadLines()
  CALL OK(n .EQ. 13, "code block and list: 13 lines")
  CALL OK(lines(2) .EQ. "## Fields", "code block: heading before")
  CALL OK(lines(4) .EQ. "```fortran", "code block: opening fence")
  CALL OK(lines(6) .EQ. "```", "code block: closing fence")
  CALL OK(lines(8) .EQ. "## Fields", "code block: heading after")
  CALL OK(lines(10) .EQ. "- nsd", "list: item")
  CALL OK(lines(12) .EQ. "## Fields", "list: heading after")
  CALL OK(ALL(lengths([1, 3, 7, 9, 11, 13]) .EQ. 0), &
          "code block and list: empty lines")
END BLOCK

! Test 3: a new file does not depend on the lines of the previous one.
! The text has the same size as the lines that the heading left in the
! first file.
BLOCK
  item = "A"
  CALL md%Initiate(filename=filename, status="REPLACE", action="WRITE")
  CALL md%OPEN()
  CALL md%WriteH1(val=item)
  CALL md%DEALLOCATE()

  CALL md%Initiate(filename=filename, status="REPLACE", action="WRITE")
  CALL md%OPEN()
  CALL md%WRITE(val="Hello")
  CALL md%WriteH2(val=sub)
  CALL md%DEALLOCATE()

  CALL ReadLines()
  CALL OK(n .EQ. 4, "second file: four lines")
  CALL OK(lines(1) .EQ. "Hello", "second file: text")
  CALL OK(lengths(2) .EQ. 0, "second file: empty line before h2")
  CALL OK(lines(3) .EQ. "## Fields", "second file: h2")
END BLOCK

CONTAINS

! Reads all lines of the file with their lengths, then deletes the file
SUBROUTINE ReadLines()
  CHARACTER(80) :: line, msg
  INTEGER(I4B) :: iunit, ios, length

  lines = ""
  lengths = -1
  n = 0
  OPEN (NEWUNIT=iunit, FILE=filename, STATUS="OLD", ACTION="READ")
  readLoop: DO
    line = ""
    READ (iunit, "(A)", ADVANCE="NO", SIZE=length, IOSTAT=ios, &
          IOMSG=msg) line
    IF (.NOT. IS_IOSTAT_EOR(ios)) EXIT readLoop
    n = n + 1
    IF (n .GT. SIZE(lines)) CYCLE readLoop
    lines(n) = line
    lengths(n) = length
  END DO readLoop
  CLOSE (iunit, STATUS="DELETE")
END SUBROUTINE ReadLines

END PROGRAM main
