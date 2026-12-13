!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Close a code fence in a markdown file
!
! A MarkdownFile_ is opened for writing. A code block is written with
! StartCodeFence, one code line and EndCodeFence. The file is closed
! and its lines are read back.
!
! The tests check that:
!
! - EndCodeFence writes three backticks after the code line,
! - a blank line follows the closing fence.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE MarkdownFile_Class, ONLY: MarkdownFile_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "EndCodeFence_test_1.md"
TYPE(MarkdownFile_) :: md
CHARACTER(80) :: lines(10)
INTEGER(I4B) :: n

CALL e%SetQuietMode(math%yes)

CALL md%Initiate(filename=filename, status="REPLACE", action="WRITE")
CALL md%OPEN()
CALL md%StartCodeFence(lang="fortran")
CALL md%WRITE(val="x = 1")
CALL md%EndCodeFence()
CALL md%DEALLOCATE()

CALL ReadLines(filename, lines, n)

! Test 1: the closing fence follows the code
BLOCK
  CALL OK(n .EQ. 5, "EndCodeFence: five lines")
  CALL OK(lines(2) .EQ. "```fortran", "EndCodeFence: opening fence")
  CALL OK(lines(3) .EQ. "x = 1", "EndCodeFence: code line")
  CALL OK(lines(4) .EQ. "```", "EndCodeFence: closing fence")
END BLOCK

! Test 2: a blank line after the closing fence
BLOCK
  CALL OK(LEN_TRIM(lines(5)) .EQ. 0, "EndCodeFence: blank line after")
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
