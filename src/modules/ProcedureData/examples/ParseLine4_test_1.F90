!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Parse the END INTERFACE line
!
! ParseLine4 reads the last line of a procedure interface. It adds the
! line to the code of the procedure. In debug mode it checks that the
! line starts with END INTERFACE.
!
! The test reads a whole interface with ParseLine1 to ParseLine4 and
! checks that the code holds the END INTERFACE line.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE ProcedureData_Class, ONLY: ProcedureData_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "ParseLine4_test_1.txt"
TYPE(ProcedureData_) :: proc

CALL e%SetQuietMode(math%yes)

! Test 1: END INTERFACE is added to the code
BLOCK
  CALL proc%ParseLine1(String("INTERFACE"))
  CALL proc%ParseLine2(String("  MODULE SUBROUTINE obj_Foo(obj)"))
  CALL proc%ParseLine3(String("  END SUBROUTINE obj_Foo"))
  CALL proc%ParseLine4(String("END INTERFACE"))
  CALL OK(HasLine(proc, "END INTERFACE"), "END INTERFACE in code")
  CALL OK(HasLine(proc, "MODULE SUBROUTINE obj_Foo(obj)"), &
          "second line in code")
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
