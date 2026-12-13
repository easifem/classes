!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Parse the header line of a user type
!
! ParseLine1 reads the four header templates of its docblock.
! The name comes from GetName. The flags come from Display, which
! writes to a scratch file whose lines are read back.
!
! The tests check name, isChild and isAbstract for:
!
! - `TYPE :: Name_`,
! - `TYPE, EXTENDS(Parent_) :: Name_`,
! - `TYPE, ABSTRACT :: Name_`,
! - `TYPE, ABSTRACT, EXTENDS(Parent_) :: Name_`.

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

! Test 1: plain type
BLOCK
  TYPE(UserTypeData_) :: obj
  aline = "TYPE :: UserTypeData_"
  CALL obj%ParseLine1(aline)
  nm = obj%GetName()
  CALL DisplayLines(obj, lines, n)
  CALL OK(nm%chars() .EQ. "UserTypeData_", "plain: name")
  CALL OK(FindLine(lines, n, "isChild: FALSE") .GT. 0, "plain: isChild")
  CALL OK(FindLine(lines, n, "isAbstract: FALSE") .GT. 0, &
          "plain: isAbstract")
END BLOCK

! Test 2: child type
BLOCK
  TYPE(UserTypeData_) :: obj
  aline = "TYPE, EXTENDS(ParentClass_) :: ChildClass_"
  CALL obj%ParseLine1(aline)
  nm = obj%GetName()
  CALL DisplayLines(obj, lines, n)
  CALL OK(nm%chars() .EQ. "ChildClass_", "child: name")
  CALL OK(FindLine(lines, n, "isChild: TRUE") .GT. 0, "child: isChild")
  CALL OK(FindLine(lines, n, "isAbstract: FALSE") .GT. 0, &
          "child: isAbstract")
END BLOCK

! Test 3: abstract type
BLOCK
  TYPE(UserTypeData_) :: obj
  aline = "TYPE, ABSTRACT :: Class_"
  CALL obj%ParseLine1(aline)
  nm = obj%GetName()
  CALL DisplayLines(obj, lines, n)
  CALL OK(nm%chars() .EQ. "Class_", "abstract: name")
  CALL OK(FindLine(lines, n, "isChild: FALSE") .GT. 0, &
          "abstract: isChild")
  CALL OK(FindLine(lines, n, "isAbstract: TRUE") .GT. 0, &
          "abstract: isAbstract")
END BLOCK

! Test 4: abstract child type with leading blanks
BLOCK
  TYPE(UserTypeData_) :: obj
  aline = "  TYPE, ABSTRACT, EXTENDS(AbstractField_) :: AbstractNodeField_"
  CALL obj%ParseLine1(aline)
  nm = obj%GetName()
  CALL DisplayLines(obj, lines, n)
  CALL OK(nm%chars() .EQ. "AbstractNodeField_", "both: name")
  CALL OK(FindLine(lines, n, "isChild: TRUE") .GT. 0, "both: isChild")
  CALL OK(FindLine(lines, n, "isAbstract: TRUE") .GT. 0, &
          "both: isAbstract")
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
