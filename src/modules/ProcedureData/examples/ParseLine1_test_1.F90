!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Parse the first line of a procedure interface
!
! ParseLine1 reads the INTERFACE line of a procedure interface. It sets
! isGeneric and isAbstract. The flags are private, so the tests read
! them from the output of Display.
!
! The tests check that:
!
! - `INTERFACE` gives a plain interface,
! - `INTERFACE Initiate` gives a generic interface,
! - `ABSTRACT INTERFACE` gives an abstract interface that is not
!   generic,
! - `INTERFACE ! comment` gives a plain interface: the comment is not
!   a generic name.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE ProcedureData_Class, ONLY: ProcedureData_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "ParseLine1_test_1.txt"

CALL e%SetQuietMode(math%yes)

! Test 1: INTERFACE
BLOCK
  TYPE(ProcedureData_) :: proc
  CALL proc%ParseLine1(String("INTERFACE"))
  CALL OK(HasLine(proc, "isGeneric: FALSE"), "INTERFACE: not generic")
  CALL OK(HasLine(proc, "isAbstract: FALSE"), "INTERFACE: not abstract")
END BLOCK

! Test 2: INTERFACE Initiate
BLOCK
  TYPE(ProcedureData_) :: proc
  CALL proc%ParseLine1(String("INTERFACE Initiate"))
  CALL OK(HasLine(proc, "isGeneric: TRUE"), "generic: generic")
  CALL OK(HasLine(proc, "isAbstract: FALSE"), "generic: not abstract")
END BLOCK

! Test 3: ABSTRACT INTERFACE
BLOCK
  TYPE(ProcedureData_) :: proc
  CALL proc%ParseLine1(String("ABSTRACT INTERFACE"))
  CALL OK(HasLine(proc, "isAbstract: TRUE"), "abstract: abstract")
  CALL OK(HasLine(proc, "isGeneric: FALSE"), "abstract: not generic")
END BLOCK

! Test 4: INTERFACE followed by a comment
BLOCK
  TYPE(ProcedureData_) :: proc
  CALL proc%ParseLine1(String("INTERFACE ! comment"))
  CALL OK(HasLine(proc, "isGeneric: FALSE"), "comment: not generic")
  CALL OK(HasLine(proc, "isAbstract: FALSE"), "comment: not abstract")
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
