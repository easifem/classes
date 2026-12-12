!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Point a field of a user type to an entry
!
! Two fields are allocated and the second one is pointed to an entry.
! The entry is declared with TARGET, so the pointer stays valid.
! Display writes the object to a scratch file, whose lines are read
! back.
!
! The tests check that:
!
! - only the second field is set,
! - the set field shows the name and doc of the entry,
! - the pointer follows later changes of the entry.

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
CALL obj%AllocateFields(2)

aline = "nsd"
CALL field%SetName(aline)
aline = "!! spatial dimension"
CALL field%SetDoc(aline)

CALL obj%SetFieldPointer(indx=2, val=field)
CALL DisplayLines(obj, lines, n)

! Test 1: only the second field is set
BLOCK
  CALL OK(FindLine(lines, n, "obj%fields(1)%ptr ASSOCIATED: FALSE") &
          .GT. 0, "field 1 not set")
  CALL OK(FindLine(lines, n, "obj%fields(2)%ptr ASSOCIATED: TRUE") &
          .GT. 0, "field 2 set")
END BLOCK

! Test 2: the field shows the entry
BLOCK
  CALL OK(FindLine(lines, n, "name:nsd") .GT. 0, "entry name")
  CALL OK(FindLine(lines, n, "doc:!! spatial dimension") .GT. 0, &
          "entry doc")
END BLOCK

! Test 3: the pointer follows changes of the entry
BLOCK
  aline = "tdim"
  CALL field%SetName(aline)
  CALL DisplayLines(obj, lines, n)
  CALL OK(FindLine(lines, n, "name:tdim") .GT. 0, "entry changed")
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
