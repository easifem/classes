!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Allocate the fields of a user type
!
! Display writes the object to a scratch file, whose lines are read
! back to see the fields.
!
! The tests check that:
!
! - AllocateFields(3) gives three fields, none of them set,
! - the methods stay unallocated,
! - AllocateFields(0) gives an allocated list of size zero.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
USE UserTypeData_Class, ONLY: UserTypeData_
IMPLICIT NONE

TYPE(String) :: aline
CHARACTER(80) :: lines(30)
INTEGER(I4B) :: n

CALL e%SetQuietMode(math%yes)

! Test 1: three fields, none set
BLOCK
  TYPE(UserTypeData_) :: obj
  aline = "Mesh_"
  CALL obj%SetName(aline)
  CALL obj%AllocateFields(3)
  CALL DisplayLines(obj, lines, n)
  CALL OK(FindLine(lines, n, "fields ALLOCATED: TRUE") .GT. 0, &
          "three: allocated")
  CALL OK(FindLine(lines, n, "obj%fields(1)%ptr ASSOCIATED: FALSE") &
          .GT. 0, "three: field 1 not set")
  CALL OK(FindLine(lines, n, "obj%fields(3)%ptr ASSOCIATED: FALSE") &
          .GT. 0, "three: field 3 not set")
  CALL OK(FindLine(lines, n, "obj%fields(4)%ptr ASSOCIATED: FALSE") &
          .EQ. 0, "three: no field 4")
END BLOCK

! Test 2: the methods stay unallocated
BLOCK
  CALL OK(FindLine(lines, n, "methods ALLOCATED: FALSE") .GT. 0, &
          "three: methods not allocated")
END BLOCK

! Test 3: zero fields
BLOCK
  TYPE(UserTypeData_) :: obj
  aline = "Mesh_"
  CALL obj%SetName(aline)
  CALL obj%AllocateFields(0)
  CALL DisplayLines(obj, lines, n)
  CALL OK(FindLine(lines, n, "fields ALLOCATED: TRUE") .GT. 0, &
          "zero: allocated")
  CALL OK(FindLine(lines, n, "obj%fields(1)%ptr ASSOCIATED: FALSE") &
          .EQ. 0, "zero: no field 1")
END BLOCK

CONTAINS

! Displays obj to a scratch file and reads its lines back
SUBROUTINE DisplayLines(utype, buf, nline)
  TYPE(UserTypeData_), INTENT(INOUT) :: utype
  CHARACTER(80), INTENT(OUT) :: buf(:)
  INTEGER(I4B), INTENT(OUT) :: nline
  CHARACTER(80) :: line, msg
  INTEGER(I4B) :: iunit, ios

  OPEN (NEWUNIT=iunit, STATUS="SCRATCH", ACTION="READWRITE")
  CALL utype%Display(msg="obj", unitNo=iunit)
  REWIND (iunit)
  buf = ""
  nline = 0
  readLoop: DO
    READ (iunit, "(A)", IOSTAT=ios, IOMSG=msg) line
    IF (ios .NE. 0) EXIT readLoop
    nline = nline + 1
    IF (nline .LE. SIZE(buf)) buf(nline) = line
  END DO readLoop
  CLOSE (iunit)
END SUBROUTINE DisplayLines

! Returns the index of the first line equal to text, or 0
FUNCTION FindLine(buf, nline, text) RESULT(ans)
  CHARACTER(80), INTENT(IN) :: buf(:)
  INTEGER(I4B), INTENT(IN) :: nline
  CHARACTER(*), INTENT(IN) :: text
  INTEGER(I4B) :: ans
  INTEGER(I4B) :: ii

  ans = 0
  DO ii = 1, MIN(nline, SIZE(buf))
    IF (buf(ii) .EQ. text) THEN
      ans = ii
      RETURN
    END IF
  END DO
END FUNCTION FindLine

END PROGRAM main
