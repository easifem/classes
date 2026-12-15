!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: Reset a ProcedureData_ and release its argument entries
!
! Deallocate resets the flags and the strings and deallocates `args`.
! Without `isOwner`, it only nullifies the argument pointers. With
! `isOwner=.TRUE.`, it deallocates the entries too. After Deallocate,
! AllocateArgs can be called again.
!
! The tests check that:
!
! - Deallocate without isOwner resets the flags and `args`, and the
!   TARGET entry is not touched,
! - AllocateArgs works again after Deallocate,
! - Deallocate with isOwner=.TRUE. frees entries made with ALLOCATE.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE ProcedureData_Class, ONLY: ProcedureData_
USE ProcedureData_Class, ONLY: ProcedureEntry_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "Deallocate_test_1.txt"

CALL e%SetQuietMode(math%yes)

! Test 1: Deallocate without isOwner, entry is a TARGET variable
BLOCK
  TYPE(ProcedureData_) :: proc
  TYPE(ProcedureEntry_), TARGET :: arg1

  CALL arg1%SetName(String("  INTEGER(I4B), INTENT(IN) :: val"))
  CALL arg1%SetDoc(String("  !! value to set"))

  CALL proc%ParseLine1(String("INTERFACE Initiate"))
  CALL proc%ParseLine2(String("  MODULE SUBROUTINE obj_Foo(obj, val)"))
  CALL proc%AllocateArgs(1)
  CALL proc%SetArgPointer(indx=1, val=arg1)
  CALL OK(HasLine(proc, "isGeneric: TRUE"), "before: generic")
  CALL OK(HasLine(proc, "isSubroutine: TRUE"), "before: subroutine")

  CALL proc%DEALLOCATE()
  CALL OK(HasLine(proc, "args ALLOCATED: FALSE"), "args deallocated")
  CALL OK(HasLine(proc, "isGeneric: FALSE"), "isGeneric reset")
  CALL OK(HasLine(proc, "isSubroutine: FALSE"), "isSubroutine reset")
  CALL OK(.NOT. HasLine(proc, "MODULE SUBROUTINE obj_Foo(obj, val)"), &
          "code reset")

  ! Test 2: AllocateArgs works again, the old entry is still usable
  CALL proc%AllocateArgs(1)
  CALL OK(HasLine(proc, "args ALLOCATED: TRUE"), "allocate again")
  CALL OK(HasLine(proc, "obj%args(1)%ptr ASSOCIATED: FALSE"), &
          "new args(1) not associated")
  CALL proc%SetArgPointer(indx=1, val=arg1)
  CALL OK(HasLine(proc, "name:INTEGER(I4B), INTENT(IN) :: val"), &
          "TARGET entry kept")
  CALL proc%DEALLOCATE()
END BLOCK

! Test 3: Deallocate with isOwner=.TRUE., entries made with ALLOCATE
BLOCK
  TYPE(ProcedureData_) :: proc
  TYPE(ProcedureEntry_), POINTER :: afield
  INTEGER(I4B) :: ii

  CALL proc%ParseLine1(String("INTERFACE"))
  CALL proc%AllocateArgs(2)
  DO ii = 1, 2
    ALLOCATE (afield)
    CALL afield%SetName(String("  INTEGER(I4B), INTENT(IN) :: val"))
    CALL proc%SetArgPointer(indx=ii, val=afield)
  END DO
  afield => NULL()
  CALL OK(HasLine(proc, "obj%args(2)%ptr ASSOCIATED: TRUE"), &
          "owner: args(2) associated")

  CALL proc%DEALLOCATE(isOwner=math%yes)
  CALL OK(HasLine(proc, "args ALLOCATED: FALSE"), &
          "owner: args deallocated")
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
