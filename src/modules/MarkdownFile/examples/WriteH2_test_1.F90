!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Write an h2 heading to a markdown file
!
! A MarkdownFile_ is opened for writing. WriteH2 is called, the file
! is closed and its lines are read back.
!
! The tests check that:
!
! - the heading line is `## ` followed by the text,
! - a blank line is written before and after the heading.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE MarkdownFile_Class, ONLY: MarkdownFile_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "WriteH2_test_1.md"
TYPE(MarkdownFile_) :: md
TYPE(String) :: val
CHARACTER(80) :: lines(10)
INTEGER(I4B) :: n

CALL e%SetQuietMode(math%yes)

CALL md%Initiate(filename=filename, status="REPLACE", action="WRITE")
CALL md%OPEN()
val = "Fields"
CALL md%WriteH2(val=val)
CALL md%DEALLOCATE()

CALL ReadLines(filename, lines, n)

! Test 1: the heading line
BLOCK
  CALL OK(n .EQ. 3, "WriteH2: three lines")
  CALL OK(lines(2) .EQ. "## Fields", "WriteH2: heading")
END BLOCK

! Test 2: blank lines around the heading
BLOCK
  CALL OK(LEN_TRIM(lines(1)) .EQ. 0, "WriteH2: blank line before")
  CALL OK(LEN_TRIM(lines(3)) .EQ. 0, "WriteH2: blank line after")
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
