!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Display the content of a user type
!
! A UserTypeData_ is filled from a header line. One field is set.
! Display writes to a scratch file, whose lines are read back.
!
! The tests check that Display writes:
!
! - the name, isChild and isAbstract,
! - whether fields and methods are allocated,
! - the name and doc of each field that is set.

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

aline = "TYPE, EXTENDS(Mesh_) :: FEMesh_"
CALL obj%ParseLine1(aline)
CALL obj%AllocateFields(2)
aline = "nsd"
CALL field%SetName(aline)
aline = "!! spatial dimension"
CALL field%SetDoc(aline)
CALL obj%SetFieldPointer(indx=1, val=field)

CALL DisplayLines(obj, lines, n)

! Test 1: name and logical flags
BLOCK
  CALL OK(FindLine(lines, n, "name:FEMesh_") .GT. 0, "Display: name")
  CALL OK(FindLine(lines, n, "isChild: TRUE") .GT. 0, "Display: isChild")
  CALL OK(FindLine(lines, n, "isAbstract: FALSE") .GT. 0, &
          "Display: isAbstract")
END BLOCK

! Test 2: allocation status of fields and methods
BLOCK
  CALL OK(FindLine(lines, n, "fields ALLOCATED: TRUE") .GT. 0, &
          "Display: fields allocated")
  CALL OK(FindLine(lines, n, "methods ALLOCATED: FALSE") .GT. 0, &
          "Display: methods not allocated")
END BLOCK

! Test 3: field entries
BLOCK
  CALL OK(FindLine(lines, n, "obj%fields(1)%ptr ASSOCIATED: TRUE") &
          .GT. 0, "Display: field 1 set")
  CALL OK(FindLine(lines, n, "obj%fields(2)%ptr ASSOCIATED: FALSE") &
          .GT. 0, "Display: field 2 not set")
  CALL OK(FindLine(lines, n, "name:nsd") .GT. 0, "Display: field name")
  CALL OK(FindLine(lines, n, "doc:!! spatial dimension") .GT. 0, &
          "Display: field doc")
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
