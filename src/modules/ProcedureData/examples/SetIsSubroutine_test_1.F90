!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Set the isSubroutine flag of a ProcedureData_
!
! SetIsSubroutine stores `val` in isSubroutine. The flag is private, so
! the test reads it from the output of Display.
!
! The tests check that the flag is false by default, and that
! SetIsSubroutine sets it to true and back to false.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE ProcedureData_Class, ONLY: ProcedureData_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "SetIsSubroutine_test_1.txt"
TYPE(ProcedureData_) :: proc

CALL e%SetQuietMode(math%yes)

! Test 1: default
BLOCK
  CALL OK(HasLine(proc, "isSubroutine: FALSE"), "default false")
END BLOCK

! Test 2: set to true
BLOCK
  CALL proc%SetIsSubroutine(math%yes)
  CALL OK(HasLine(proc, "isSubroutine: TRUE"), "set true")
END BLOCK

! Test 3: set to false
BLOCK
  CALL proc%SetIsSubroutine(math%no)
  CALL OK(HasLine(proc, "isSubroutine: FALSE"), "set false")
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
