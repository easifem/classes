!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: ParseLine1 with lower case keywords and without ::
!
! ParseLine1 reads the keywords in any case. It looks for them only
! in the attributes before `::`, one attribute at a time. Without
! `::`, the name is the word after `TYPE`.
!
! The name comes from GetName. The flags come from Display, which
! writes to a scratch file whose lines are read back.
!
! The tests check name, isChild and isAbstract for:
!
! - `type, extends(Parent_) :: Child_` (lower case),
! - `type, abstract :: Class_` (lower case),
! - `TYPE Plain_` (no `::`),
! - `TYPE :: ABSTRACTOR_` (keyword inside the name),
! - `TYPE, EXTENDS(ABSTRACTFIELD_) :: Node_` (keyword inside the
!   parent name).

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
USE UserTypeData_Class, ONLY: UserTypeData_
IMPLICIT NONE

TYPE(String) :: aline, nm
CHARACTER(80) :: lines(30)
INTEGER(I4B) :: n

CALL e%SetQuietMode(math%yes)

! Test 1: lower case child type
BLOCK
  TYPE(UserTypeData_) :: obj
  aline = "type, extends(Parent_) :: Child_"
  CALL obj%ParseLine1(aline)
  nm = obj%GetName()
  CALL DisplayLines(obj, lines, n)
  CALL OK(nm%chars() .EQ. "Child_", "lower child: name")
  CALL OK(FindLine(lines, n, "isChild: TRUE") .GT. 0, &
          "lower child: isChild")
  CALL OK(FindLine(lines, n, "isAbstract: FALSE") .GT. 0, &
          "lower child: isAbstract")
END BLOCK

! Test 2: lower case abstract type
BLOCK
  TYPE(UserTypeData_) :: obj
  aline = "type, abstract :: Class_"
  CALL obj%ParseLine1(aline)
  nm = obj%GetName()
  CALL DisplayLines(obj, lines, n)
  CALL OK(nm%chars() .EQ. "Class_", "lower abstract: name")
  CALL OK(FindLine(lines, n, "isChild: FALSE") .GT. 0, &
          "lower abstract: isChild")
  CALL OK(FindLine(lines, n, "isAbstract: TRUE") .GT. 0, &
          "lower abstract: isAbstract")
END BLOCK

! Test 3: header without ::
BLOCK
  TYPE(UserTypeData_) :: obj
  aline = "TYPE Plain_"
  CALL obj%ParseLine1(aline)
  nm = obj%GetName()
  CALL DisplayLines(obj, lines, n)
  CALL OK(nm%chars() .EQ. "Plain_", "no sep: name")
  CALL OK(FindLine(lines, n, "isChild: FALSE") .GT. 0, &
          "no sep: isChild")
  CALL OK(FindLine(lines, n, "isAbstract: FALSE") .GT. 0, &
          "no sep: isAbstract")
END BLOCK

! Test 4: keyword inside the type name
BLOCK
  TYPE(UserTypeData_) :: obj
  aline = "TYPE :: ABSTRACTOR_"
  CALL obj%ParseLine1(aline)
  nm = obj%GetName()
  CALL DisplayLines(obj, lines, n)
  CALL OK(nm%chars() .EQ. "ABSTRACTOR_", "keyword name: name")
  CALL OK(FindLine(lines, n, "isAbstract: FALSE") .GT. 0, &
          "keyword name: isAbstract")
END BLOCK

! Test 5: keyword inside the parent name
BLOCK
  TYPE(UserTypeData_) :: obj
  aline = "TYPE, EXTENDS(ABSTRACTFIELD_) :: Node_"
  CALL obj%ParseLine1(aline)
  nm = obj%GetName()
  CALL DisplayLines(obj, lines, n)
  CALL OK(nm%chars() .EQ. "Node_", "keyword parent: name")
  CALL OK(FindLine(lines, n, "isChild: TRUE") .GT. 0, &
          "keyword parent: isChild")
  CALL OK(FindLine(lines, n, "isAbstract: FALSE") .GT. 0, &
          "keyword parent: isAbstract")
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
