!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Set the doc of a user type entry
!
! The entry is pointed to by a method of a UserTypeData_. Display
! writes the user type to a scratch file, whose lines are read back
! to see the entry.
!
! The tests check that:
!
! - SetDoc removes the blanks before and after the doc,
! - a second call replaces the doc.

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
TYPE(UserTypeEntry_), TARGET :: method
TYPE(String) :: aline
CHARACTER(80) :: lines(30)
INTEGER(I4B) :: n

CALL e%SetQuietMode(math%yes)

aline = "Mesh_"
CALL obj%SetName(aline)
CALL obj%AllocateMethods(1)
aline = "Display"
CALL method%SetName(aline)
CALL obj%SetMethodPointer(indx=1, val=method)

! Test 1: blanks are removed
BLOCK
  aline = "    !! display the mesh   "
  CALL method%SetDoc(aline)
  CALL DisplayLines(obj, lines, n)
  CALL OK(FindLine(lines, n, "doc:!! display the mesh") .GT. 0, &
          "SetDoc: blanks removed")
END BLOCK

! Test 2: a second call replaces the doc
BLOCK
  aline = "!! print the mesh"
  CALL method%SetDoc(aline)
  CALL DisplayLines(obj, lines, n)
  CALL OK(FindLine(lines, n, "doc:!! print the mesh") .GT. 0, &
          "SetDoc: replaced")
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
