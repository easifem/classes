!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Start a code fence in a markdown file
!
! A MarkdownFile_ is opened for writing. StartCodeFence is called,
! the file is closed and its lines are read back.
!
! The tests check that:
!
! - a blank line comes first, then three backticks and the language,
! - an empty language gives three backticks only.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE MarkdownFile_Class, ONLY: MarkdownFile_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "StartCodeFence_test_1.md"
TYPE(MarkdownFile_) :: md
CHARACTER(80) :: lines(10)
INTEGER(I4B) :: n

CALL e%SetQuietMode(math%yes)

! Test 1: code fence with a language
BLOCK
  CALL md%Initiate(filename=filename, status="REPLACE", action="WRITE")
  CALL md%OPEN()
  CALL md%StartCodeFence(lang="fortran")
  CALL md%DEALLOCATE()

  CALL ReadLines(filename, lines, n)
  CALL OK(n .EQ. 2, "fortran: two lines")
  CALL OK(LEN_TRIM(lines(1)) .EQ. 0, "fortran: blank line before")
  CALL OK(lines(2) .EQ. "```fortran", "fortran: fence line")
END BLOCK

! Test 2: code fence without a language
BLOCK
  CALL md%Initiate(filename=filename, status="REPLACE", action="WRITE")
  CALL md%OPEN()
  CALL md%StartCodeFence(lang="")
  CALL md%DEALLOCATE()

  CALL ReadLines(filename, lines, n)
  CALL OK(n .EQ. 2, "no language: two lines")
  CALL OK(lines(2) .EQ. "```", "no language: fence line")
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
