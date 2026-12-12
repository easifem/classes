!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Set the doc of a ProcedureEntry_
!
! ProcedureEntry_%SetDoc removes the leading and trailing blanks of
! `val` and stores it as the doc of the argument.
!
! The test points a procedure to the entry and reads the doc from the
! display of the procedure.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE ProcedureData_Class, ONLY: ProcedureData_
USE ProcedureData_Class, ONLY: ProcedureEntry_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "SetDoc_test_1.txt"
TYPE(ProcedureData_) :: proc
TYPE(ProcedureEntry_), TARGET :: arg1

CALL e%SetQuietMode(math%yes)

! Test 1: SetDoc trims the doc
BLOCK
  CALL arg1%SetName(String("INTEGER(I4B), INTENT(IN) :: n"))
  CALL arg1%SetDoc(String("     !! number of nodes   "))
  CALL proc%AllocateArgs(1)
  CALL proc%SetArgPointer(indx=1, val=arg1)
  ! String%Display trims its message, so no blank follows "doc:"
  CALL OK(HasLine(proc, "doc:!! number of nodes"), "doc trimmed")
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
