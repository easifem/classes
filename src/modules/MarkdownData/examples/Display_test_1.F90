!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Testing Display method of MarkdownData class

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE MarkdownData_Class, ONLY: MarkdownData_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(MarkdownData_) :: obj

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(frontmatter=String("title: Display"), &
                  content=String("some text"))

! Test 1: display on standard output
BLOCK
  CALL obj%Display("MarkdownData on stdout:")
  CALL OK(.TRUE., "Display to stdout")
END BLOCK

! Test 2: display to a file unit; output holds message and data
BLOCK
  INTEGER(I4B) :: unitno, ios
  CHARACTER(256) :: line, iomsg
  LOGICAL :: hasMsg, hasFront, hasContent

  hasMsg = .FALSE.
  hasFront = .FALSE.
  hasContent = .FALSE.

  OPEN (newunit=unitno, status="SCRATCH", action="READWRITE")
  CALL obj%Display("MarkdownData on unit", unitNo=unitno)
  REWIND (unitno)
  readLoop: DO
    READ (unitno, "(A)", iostat=ios, iomsg=iomsg) line
    IF (ios .NE. 0) EXIT readLoop
    IF (INDEX(line, "MarkdownData on unit") .GT. 0) hasMsg = .TRUE.
    IF (INDEX(line, "title: Display") .GT. 0) hasFront = .TRUE.
    IF (INDEX(line, "some text") .GT. 0) hasContent = .TRUE.
  END DO readLoop
  CLOSE (unitno)

  CALL OK(hasMsg, "Display writes message")
  CALL OK(hasFront, "Display writes frontmatter")
  CALL OK(hasContent, "Display writes content")
END BLOCK
END PROGRAM main
