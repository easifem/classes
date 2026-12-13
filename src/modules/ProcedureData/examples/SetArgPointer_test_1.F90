!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Point an argument of a ProcedureData_ to a ProcedureEntry_
!
! SetArgPointer makes `args(indx)` point to `val`. It also adds the name
! and the doc of `val` to the code of the procedure, one line each.
! Call AllocateArgs first. `val` must be a TARGET that lives as long as
! the procedure data.
!
! The tests check that:
!
! - after setting args(1), args(1) is associated and args(2) is not,
! - the name and doc of the entry are in the code and in the display.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE ProcedureData_Class, ONLY: ProcedureData_
USE ProcedureData_Class, ONLY: ProcedureEntry_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "SetArgPointer_test_1.txt"
TYPE(ProcedureData_) :: proc
TYPE(ProcedureEntry_), TARGET :: arg1

CALL e%SetQuietMode(math%yes)

CALL proc%ParseLine1(String("INTERFACE"))
CALL proc%ParseLine2(String("  MODULE SUBROUTINE obj_Foo(obj, val)"))
CALL proc%AllocateArgs(2)

CALL arg1%SetName(String("  INTEGER(I4B), INTENT(IN) :: val"))
CALL arg1%SetDoc(String("  !! value to set"))

! Test 1: args(1) points to arg1
BLOCK
  CALL proc%SetArgPointer(indx=1, val=arg1)
  CALL OK(HasLine(proc, "obj%args(1)%ptr ASSOCIATED: TRUE"), &
          "args(1) associated")
  CALL OK(HasLine(proc, "obj%args(2)%ptr ASSOCIATED: FALSE"), &
          "args(2) not associated")
END BLOCK

! Test 2: name and doc of arg1
BLOCK
  CALL OK(HasLine(proc, "INTEGER(I4B), INTENT(IN) :: val"), &
          "name in code")
  CALL OK(HasLine(proc, "!! value to set"), "doc in code")
  ! String%Display trims its message, so no blank follows "name:"
  CALL OK(HasLine(proc, "name:INTEGER(I4B), INTENT(IN) :: val"), &
          "name of args(1)")
  CALL OK(HasLine(proc, "doc:!! value to set"), "doc of args(1)")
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
