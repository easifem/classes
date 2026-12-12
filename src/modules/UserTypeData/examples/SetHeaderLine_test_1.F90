!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Set the header line of a user type
!
! The header line is the first line of the code blocks in the page
! that GenerateMarkdownDocs writes. The test sets a header line with
! blanks, writes the page `HeaderMesh_.md` and reads its lines back.
!
! The tests check that:
!
! - the header line follows the opening fence,
! - SetHeaderLine removes the blanks before and after the line.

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
INTEGER(I4B) :: n, ifence

CALL e%SetQuietMode(math%yes)

aline = "HeaderMesh_"
CALL obj%SetName(aline)
aline = "    TYPE, EXTENDS(Mesh_) :: HeaderMesh_   "
CALL obj%SetHeaderLine(aline)
CALL obj%AllocateFields(0)

CALL obj%GenerateMarkdownDocs()
CALL ReadLines("HeaderMesh_.md", lines, n)
ifence = FindLine(lines, n, "```fortran")

! Test 1: the header line follows the opening fence
BLOCK
  CALL OK(ifence .GT. 0, "SetHeaderLine: code block written")
  CALL OK(lines(ifence + 1) .EQ. "TYPE, EXTENDS(Mesh_) :: HeaderMesh_", &
          "SetHeaderLine: blanks removed")
END BLOCK

! Test 2: the line has no leading blanks
BLOCK
  CALL OK(lines(ifence + 1)(1:1) .EQ. "T", &
          "SetHeaderLine: no leading blank")
END BLOCK

CONTAINS

! Reads all lines of the file, then deletes the file
SUBROUTINE ReadLines(fname, buf, nline)
  CHARACTER(*), INTENT(IN) :: fname
  CHARACTER(80), INTENT(OUT) :: buf(:)
  INTEGER(I4B), INTENT(OUT) :: nline
  CHARACTER(80) :: line, msg
  INTEGER(I4B) :: iunit, ios

  buf = ""
  nline = 0
  OPEN (NEWUNIT=iunit, FILE=fname, STATUS="OLD", ACTION="READ")
  readLoop: DO
    READ (iunit, "(A)", IOSTAT=ios, IOMSG=msg) line
    IF (ios .NE. 0) EXIT readLoop
    nline = nline + 1
    IF (nline .LE. SIZE(buf)) buf(nline) = line
  END DO readLoop
  CLOSE (iunit, STATUS="DELETE")
END SUBROUTINE ReadLines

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
