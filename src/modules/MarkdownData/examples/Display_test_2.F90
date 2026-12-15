!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Testing Display method of MarkdownData class with an
!          INTENT(IN) object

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

! Test 1: display an INTENT(IN) object to a file unit
BLOCK
  INTEGER(I4B) :: unitno, ios
  CHARACTER(256) :: line, iomsg
  LOGICAL :: hasFront, hasContent

  hasFront = .FALSE.
  hasContent = .FALSE.

  OPEN (newunit=unitno, status="SCRATCH", action="READWRITE")
  CALL Show(obj, unitno)
  REWIND (unitno)
  readLoop: DO
    READ (unitno, "(A)", iostat=ios, iomsg=iomsg) line
    IF (ios .NE. 0) EXIT readLoop
    IF (INDEX(line, "title: Display") .GT. 0) hasFront = .TRUE.
    IF (INDEX(line, "some text") .GT. 0) hasContent = .TRUE.
  END DO readLoop
  CLOSE (unitno)

  CALL OK(hasFront, "Display of INTENT(IN) object writes frontmatter")
  CALL OK(hasContent, "Display of INTENT(IN) object writes content")
END BLOCK

CONTAINS

SUBROUTINE Show(md, unitno)
  TYPE(MarkdownData_), INTENT(IN) :: md
  !! the markdown data to display
  INTEGER(I4B), INTENT(IN) :: unitno
  !! unit number of the output

  CALL md%Display("MarkdownData", unitNo=unitno)
END SUBROUTINE Show

END PROGRAM main
