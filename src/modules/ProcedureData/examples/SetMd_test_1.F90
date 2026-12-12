!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Set the markdown data of a ProcedureData_
!
! SetMd copies `val` into the markdown data of the procedure. The copy
! removes leading and trailing blanks. Later changes to `val` do not
! change the procedure.
!
! The tests check that:
!
! - the content and frontmatter of `val` are in the display,
! - changing `val` after SetMd does not change the procedure.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE MarkdownData_Class, ONLY: MarkdownData_
USE ProcedureData_Class, ONLY: ProcedureData_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "SetMd_test_1.txt"
TYPE(ProcedureData_) :: proc
TYPE(MarkdownData_) :: mdData

CALL e%SetQuietMode(math%yes)

CALL mdData%Initiate(frontmatter=String("title: obj_Foo"), &
                     content=String("  Foo does nothing.  "))

! Test 1: SetMd copies the data
BLOCK
  CALL proc%SetMd(mdData)
  ! String%Display trims its message, so no blank follows "content:"
  CALL OK(HasLine(proc, "content:Foo does nothing."), "content")
  CALL OK(HasLine(proc, "frontmatter:title: obj_Foo"), "frontmatter")
END BLOCK

! Test 2: SetMd makes a copy
BLOCK
  CALL mdData%Initiate(frontmatter=String("title: other"), &
                       content=String("Other text."))
  CALL OK(HasLine(proc, "content:Foo does nothing."), "copy: content")
END BLOCK

CONTAINS

!> Returns true if Display of pd writes a line equal to text
!> (leading and trailing blanks are ignored).

FUNCTION HasLine(pd, text) RESULT(ans)
  TYPE(ProcedureData_), INTENT(INOUT) :: pd
  CHARACTER(*), INTENT(IN) :: text
  LOGICAL :: ans

  INTEGER(I4B) :: unitNo, ios
  CHARACTER(512) :: line, iomsg

  ans = .FALSE.
  OPEN (NEWUNIT=unitNo, FILE=filename, STATUS="REPLACE", ACTION="WRITE")
  CALL pd%Display(msg="", unitNo=unitNo)
  CLOSE (unitNo)

  OPEN (NEWUNIT=unitNo, FILE=filename, STATUS="OLD", ACTION="READ")
  readLoop: DO
    READ (unitNo, "(A)", IOSTAT=ios, IOMSG=iomsg) line
    IF (ios .NE. 0) EXIT readLoop
    IF (TRIM(ADJUSTL(line)) .EQ. text) ans = .TRUE.
  END DO readLoop
  CLOSE (unitNo, STATUS="DELETE")
END FUNCTION HasLine

END PROGRAM main
