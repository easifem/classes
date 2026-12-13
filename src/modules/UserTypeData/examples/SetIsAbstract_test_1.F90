!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Set the isAbstract flag of a user type
!
! Display writes the object to a scratch file, whose lines are read
! back to see the flag.
!
! The tests check that:
!
! - isAbstract is FALSE by default,
! - SetIsAbstract sets it to TRUE and back to FALSE.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
USE UserTypeData_Class, ONLY: UserTypeData_
IMPLICIT NONE

TYPE(UserTypeData_) :: obj
TYPE(String) :: aline
CHARACTER(80) :: lines(30)
INTEGER(I4B) :: n

CALL e%SetQuietMode(math%yes)

aline = "AbstractMesh_"
CALL obj%SetName(aline)

! Test 1: default value
BLOCK
  CALL DisplayLines(obj, lines, n)
  CALL OK(FindLine(lines, n, "isAbstract: FALSE") .GT. 0, &
          "SetIsAbstract: default FALSE")
END BLOCK

! Test 2: set to TRUE
BLOCK
  CALL obj%SetIsAbstract(math%yes)
  CALL DisplayLines(obj, lines, n)
  CALL OK(FindLine(lines, n, "isAbstract: TRUE") .GT. 0, &
          "SetIsAbstract: TRUE")
END BLOCK

! Test 3: set back to FALSE
BLOCK
  CALL obj%SetIsAbstract(math%no)
  CALL DisplayLines(obj, lines, n)
  CALL OK(FindLine(lines, n, "isAbstract: FALSE") .GT. 0, &
          "SetIsAbstract: FALSE")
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
