!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Write sublist entries to a markdown file
!
! A MarkdownFile_ is opened for writing. A list entry is written with
! WriteList, then WriteSublist is called for one entry and for an
! empty string. The file is closed and its lines are read back.
!
! The tests check that:
!
! - a sublist entry is written as two blanks, `- ` and the text,
! - an empty entry writes nothing.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE MarkdownFile_Class, ONLY: MarkdownFile_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "WriteSublist_test_1.md"
TYPE(MarkdownFile_) :: md
TYPE(String) :: val
CHARACTER(80) :: lines(10)
INTEGER(I4B) :: n

CALL e%SetQuietMode(math%yes)

CALL md%Initiate(filename=filename, status="REPLACE", action="WRITE")
CALL md%OPEN()
val = "parent"
CALL md%WriteList(val=val)
val = "child"
CALL md%WriteSublist(val=val)
val = ""
CALL md%WriteSublist(val=val)
CALL md%DEALLOCATE()

CALL ReadLines(filename, lines, n)

! Test 1: the sublist entry is indented by two blanks
BLOCK
  CALL OK(lines(1) .EQ. "- parent", "WriteSublist: parent entry")
  CALL OK(lines(2) .EQ. "  - child", "WriteSublist: child entry")
END BLOCK

! Test 2: the empty entry writes nothing
BLOCK
  CALL OK(n .EQ. 2, "WriteSublist: empty entry skipped")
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
