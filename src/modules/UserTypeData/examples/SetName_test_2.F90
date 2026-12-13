!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Set the name of a user type entry
!
! This test is for `SetName` of UserTypeEntry_. The entry is pointed
! to by a field of a UserTypeData_. Display writes the user type to a
! scratch file, whose lines are read back to see the entry.
!
! The tests check that:
!
! - SetName removes the blanks before and after the name,
! - a second call replaces the name.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
USE UserTypeData_Class, ONLY: UserTypeData_
USE UserTypeData_Class, ONLY: UserTypeEntry_
IMPLICIT NONE

TYPE(UserTypeData_) :: obj
TYPE(UserTypeEntry_), TARGET :: field
TYPE(String) :: aline
CHARACTER(80) :: lines(30)
INTEGER(I4B) :: n

CALL e%SetQuietMode(math%yes)

aline = "Mesh_"
CALL obj%SetName(aline)
CALL obj%AllocateFields(1)
CALL obj%SetFieldPointer(indx=1, val=field)

! Test 1: blanks are removed
BLOCK
  aline = "   nsd   "
  CALL field%SetName(aline)
  CALL DisplayLines(obj, lines, n)
  CALL OK(FindLine(lines, n, "name:nsd") .GT. 0, "SetName: blanks removed")
END BLOCK

! Test 2: a second call replaces the name
BLOCK
  aline = "tdim"
  CALL field%SetName(aline)
  CALL DisplayLines(obj, lines, n)
  CALL OK(FindLine(lines, n, "name:tdim") .GT. 0, "SetName: replaced")
  CALL OK(FindLine(lines, n, "name:nsd") .EQ. 0, "SetName: old name gone")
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
