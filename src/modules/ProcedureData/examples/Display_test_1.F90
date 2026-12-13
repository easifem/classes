!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Display the content of a ProcedureData_
!
! Display writes `msg`, the name, the flags, the markdown data, the code
! and the arguments of the procedure. Pass `unitNo` to write to a file.
!
! The test writes a procedure to a file and checks some of the lines:
! the message, the name, two flags and the argument count.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE ProcedureData_Class, ONLY: ProcedureData_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "Display_test_1.txt"
TYPE(ProcedureData_) :: proc

CALL e%SetQuietMode(math%yes)

CALL proc%ParseLine1(String("INTERFACE"))
CALL proc%ParseLine2(String("  MODULE SUBROUTINE obj_Foo(obj)"))

! Test 1: message and name
BLOCK
  CALL OK(HasLine(proc, "hello", "msg: hello"), "msg")
  ! String%Display trims its message, so no blank follows "name:"
  CALL OK(HasLine(proc, "hello", "name:obj_Foo"), "name")
END BLOCK

! Test 2: flags
BLOCK
  CALL OK(HasLine(proc, "hello", "isSubroutine: TRUE"), "isSubroutine")
  CALL OK(HasLine(proc, "hello", "isFunction: FALSE"), "isFunction")
END BLOCK

! Test 3: no arguments yet
BLOCK
  CALL OK(HasLine(proc, "hello", "args ALLOCATED: FALSE"), "args")
END BLOCK

CONTAINS

!> Returns true if Display of pd with message msg writes a line equal
!> to text (leading and trailing blanks are ignored).

FUNCTION HasLine(pd, msg, text) RESULT(ans)
  TYPE(ProcedureData_), INTENT(INOUT) :: pd
  CHARACTER(*), INTENT(IN) :: msg
  CHARACTER(*), INTENT(IN) :: text
  LOGICAL :: ans

  INTEGER(I4B) :: unitNo, ios
  CHARACTER(512) :: line, iomsg

  ans = .FALSE.
  OPEN (NEWUNIT=unitNo, FILE=filename, STATUS="REPLACE", ACTION="WRITE")
  CALL pd%Display(msg=msg, unitNo=unitNo)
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
