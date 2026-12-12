!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Point a method of a user type to an entry
!
! Two methods are allocated. Each one is pointed to its own entry.
! The entries are declared with TARGET, so the pointers stay valid.
! Display writes the object to a scratch file, whose lines are read
! back.
!
! The tests check that:
!
! - both methods are set,
! - each method shows the name and doc of its entry.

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
TYPE(UserTypeEntry_), TARGET :: method1, method2
TYPE(String) :: aline
CHARACTER(80) :: lines(30)
INTEGER(I4B) :: n

CALL e%SetQuietMode(math%yes)

aline = "Mesh_"
CALL obj%SetName(aline)
CALL obj%AllocateMethods(2)

aline = "Initiate"
CALL method1%SetName(aline)
aline = "!! initiate the mesh"
CALL method1%SetDoc(aline)
aline = "Display"
CALL method2%SetName(aline)
aline = "!! display the mesh"
CALL method2%SetDoc(aline)

CALL obj%SetMethodPointer(indx=1, val=method1)
CALL obj%SetMethodPointer(indx=2, val=method2)
CALL DisplayLines(obj, lines, n)

! Test 1: both methods are set
BLOCK
  CALL OK(FindLine(lines, n, "obj%methods(1)%ptr ASSOCIATED: TRUE") &
          .GT. 0, "method 1 set")
  CALL OK(FindLine(lines, n, "obj%methods(2)%ptr ASSOCIATED: TRUE") &
          .GT. 0, "method 2 set")
END BLOCK

! Test 2: each method shows its entry, in order
BLOCK
  INTEGER(I4B) :: i1, i2
  i1 = FindLine(lines, n, "name:Initiate")
  i2 = FindLine(lines, n, "name:Display")
  CALL OK(i1 .GT. 0, "method 1 name")
  CALL OK(i2 .GT. i1, "method 2 name after method 1")
  CALL OK(FindLine(lines, n, "doc:!! initiate the mesh") .GT. 0, &
          "method 1 doc")
  CALL OK(FindLine(lines, n, "doc:!! display the mesh") .GT. 0, &
          "method 2 doc")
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
