!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Set the name of a ProcedureData_ and of a ProcedureEntry_
!
! SetName removes the leading and trailing blanks of `val` and stores
! it as the name. ProcedureData_ and ProcedureEntry_ both have SetName.
!
! The tests check that:
!
! - ProcedureData_%SetName stores the trimmed name, read with GetName,
! - a second call replaces the name,
! - ProcedureEntry_%SetName stores the trimmed name (read from the
!   display of the procedure that points to the entry).

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE ProcedureData_Class, ONLY: ProcedureData_
USE ProcedureData_Class, ONLY: ProcedureEntry_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "SetName_test_1.txt"
TYPE(ProcedureData_) :: proc
TYPE(ProcedureEntry_), TARGET :: arg1
TYPE(String) :: aname

CALL e%SetQuietMode(math%yes)

! Test 1: ProcedureData_%SetName trims the name
BLOCK
  CALL proc%SetName(String("   obj_Foo   "))
  aname = proc%GetName()
  CALL OK(aname%chars() .EQ. "obj_Foo", "ProcedureData_: trimmed")
END BLOCK

! Test 2: a second call replaces the name
BLOCK
  CALL proc%SetName(String("obj_Bar"))
  aname = proc%GetName()
  CALL OK(aname%chars() .EQ. "obj_Bar", "ProcedureData_: replaced")
END BLOCK

! Test 3: ProcedureEntry_%SetName trims the name
BLOCK
  CALL arg1%SetName(String("    REAL(DFP), INTENT(IN) :: x   "))
  CALL proc%AllocateArgs(1)
  CALL proc%SetArgPointer(indx=1, val=arg1)
  ! String%Display trims its message, so no blank follows "name:"
  CALL OK(HasLine(proc, "name:REAL(DFP), INTENT(IN) :: x"), &
          "ProcedureEntry_: trimmed")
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
