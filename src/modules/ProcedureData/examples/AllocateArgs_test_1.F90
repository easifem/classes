!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Allocate the argument pointers of a ProcedureData_
!
! AllocateArgs allocates `tsize` argument pointers. Each pointer is
! not associated. Call it once; in debug mode a second call is an
! error.
!
! The tests check that:
!
! - a new object has no arguments,
! - after AllocateArgs(3) there are three pointers, none associated.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE ProcedureData_Class, ONLY: ProcedureData_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "AllocateArgs_test_1.txt"
TYPE(ProcedureData_) :: proc

CALL e%SetQuietMode(math%yes)

! Test 1: a new object has no arguments
BLOCK
  CALL OK(HasLine(proc, "args ALLOCATED: FALSE"), "new: not allocated")
END BLOCK

! Test 2: AllocateArgs(3)
BLOCK
  CALL proc%AllocateArgs(3)
  CALL OK(HasLine(proc, "args ALLOCATED: TRUE"), "allocated")
  CALL OK(HasLine(proc, "obj%args(1)%ptr ASSOCIATED: FALSE"), &
          "args(1) not associated")
  CALL OK(HasLine(proc, "obj%args(3)%ptr ASSOCIATED: FALSE"), &
          "args(3) not associated")
  CALL OK(.NOT. HasLine(proc, "obj%args(4)%ptr ASSOCIATED: FALSE"), &
          "no args(4)")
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
