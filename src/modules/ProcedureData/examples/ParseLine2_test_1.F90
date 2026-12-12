!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Parse the second line of a procedure interface
!
! ParseLine2 reads the line after the INTERFACE line. It finds the kind
! of procedure and its name. Call ParseLine1 first.
!
! The tests check that:
!
! - `MODULE SUBROUTINE obj_Foo(...)` gives a subroutine named obj_Foo,
! - `MODULE PURE FUNCTION obj_Bar(...) RESULT(ans)` gives a function
!   named obj_Bar,
! - `MODULE PROCEDURE obj_Initiate1` in a generic interface gives a
!   module procedure named obj_Initiate1,
! - `SUBROUTINE iface(obj)` in an abstract interface gives a subroutine
!   named iface.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE ProcedureData_Class, ONLY: ProcedureData_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "ParseLine2_test_1.txt"
TYPE(String) :: aname

CALL e%SetQuietMode(math%yes)

! Test 1: module subroutine
BLOCK
  TYPE(ProcedureData_) :: proc
  CALL proc%ParseLine1(String("INTERFACE"))
  CALL proc%ParseLine2(String("  MODULE SUBROUTINE obj_Foo(obj, val)"))
  aname = proc%GetName()
  CALL OK(aname%chars() .EQ. "obj_Foo", "subroutine: name")
  CALL OK(HasLine(proc, "isSubroutine: TRUE"), "subroutine: isSubroutine")
  CALL OK(HasLine(proc, "isFunction: FALSE"), "subroutine: isFunction")
  CALL OK(.NOT. proc%GetIsModuleProcedure(), &
          "subroutine: not a module procedure")
END BLOCK

! Test 2: module function
BLOCK
  TYPE(ProcedureData_) :: proc
  CALL proc%ParseLine1(String("INTERFACE"))
  CALL proc%ParseLine2( &
    String("  MODULE PURE FUNCTION obj_Bar(obj) RESULT(ans)"))
  aname = proc%GetName()
  CALL OK(aname%chars() .EQ. "obj_Bar", "function: name")
  CALL OK(HasLine(proc, "isFunction: TRUE"), "function: isFunction")
  CALL OK(HasLine(proc, "isSubroutine: FALSE"), "function: isSubroutine")
END BLOCK

! Test 3: module procedure in a generic interface
BLOCK
  TYPE(ProcedureData_) :: proc
  CALL proc%ParseLine1(String("INTERFACE Initiate"))
  CALL proc%ParseLine2(String("  MODULE PROCEDURE obj_Initiate1"))
  aname = proc%GetName()
  CALL OK(aname%chars() .EQ. "obj_Initiate1", "module procedure: name")
  CALL OK(proc%GetIsModuleProcedure(), "module procedure: flag")
END BLOCK

! Test 4: subroutine in an abstract interface
BLOCK
  TYPE(ProcedureData_) :: proc
  CALL proc%ParseLine1(String("ABSTRACT INTERFACE"))
  CALL proc%ParseLine2(String("  SUBROUTINE iface(obj)"))
  aname = proc%GetName()
  CALL OK(aname%chars() .EQ. "iface", "abstract: name")
  CALL OK(HasLine(proc, "isSubroutine: TRUE"), "abstract: isSubroutine")
  CALL OK(.NOT. proc%GetIsModuleProcedure(), &
          "abstract: not a module procedure")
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
