!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Parse the END SUBROUTINE or END FUNCTION line
!
! ParseLine3 reads the second last line of a procedure interface. It
! adds the line to the code of the procedure. In debug mode it checks
! that the line matches the kind of procedure.
!
! The tests check that:
!
! - `END SUBROUTINE obj_Foo` is added to the code of a subroutine,
! - `END FUNCTION obj_Bar` is added to the code of a function.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE ProcedureData_Class, ONLY: ProcedureData_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "ParseLine3_test_1.txt"

CALL e%SetQuietMode(math%yes)

! Test 1: END SUBROUTINE
BLOCK
  TYPE(ProcedureData_) :: proc
  CALL proc%ParseLine1(String("INTERFACE"))
  CALL proc%ParseLine2(String("  MODULE SUBROUTINE obj_Foo(obj)"))
  CALL proc%ParseLine3(String("  END SUBROUTINE obj_Foo"))
  CALL OK(HasLine(proc, "END SUBROUTINE obj_Foo"), "END SUBROUTINE")
END BLOCK

! Test 2: END FUNCTION
BLOCK
  TYPE(ProcedureData_) :: proc
  CALL proc%ParseLine1(String("INTERFACE"))
  CALL proc%ParseLine2( &
    String("  MODULE FUNCTION obj_Bar(obj) RESULT(ans)"))
  CALL proc%ParseLine3(String("  END FUNCTION obj_Bar"))
  CALL OK(HasLine(proc, "END FUNCTION obj_Bar"), "END FUNCTION")
END BLOCK

CONTAINS

!> Returns true if Display of proc writes a line equal to text
!> (leading and trailing blanks are ignored).

FUNCTION HasLine(proc, text) RESULT(ans)
  TYPE(ProcedureData_), INTENT(INOUT) :: proc
  CHARACTER(*), INTENT(IN) :: text
  LOGICAL :: ans

  INTEGER(I4B) :: unitNo, ios
  CHARACTER(512) :: line, iomsg

  ans = .FALSE.
  OPEN (NEWUNIT=unitNo, FILE=filename, STATUS="REPLACE", ACTION="WRITE")
  CALL proc%Display(msg="", unitNo=unitNo)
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
