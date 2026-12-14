!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: Display the header line, code and markdown data
!
! A UserTypeData_ is filled from its first and last lines and from a
! MarkdownData_. Display is called through an `INTENT(IN)` dummy
! argument, which works because Display does not change `obj`. It
! writes to a scratch file, whose lines are read back.
!
! The tests check that Display writes:
!
! - the header line,
! - the code, one line of the user type per output line,
! - the frontmatter and the content of the markdown data.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE MarkdownData_Class, ONLY: MarkdownData_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
USE UserTypeData_Class, ONLY: UserTypeData_
IMPLICIT NONE

TYPE(UserTypeData_) :: obj
TYPE(MarkdownData_) :: mdData
TYPE(String) :: aline, content
CHARACTER(80) :: lines(30)
INTEGER(I4B) :: n

CALL e%SetQuietMode(math%yes)

aline = "  TYPE :: ShowMesh_"
CALL obj%ParseLine1(aline)
aline = "END TYPE ShowMesh_"
CALL obj%ParseLine2(aline)

aline = "title: ShowMesh_"
content = "Mesh to show"
CALL mdData%Initiate(frontmatter=aline, content=content)
CALL obj%SetMd(mdData)

CALL DisplayLines(obj, lines, n)

! Test 1: header line
BLOCK
  CALL OK(FindLine(lines, n, "headerLine:TYPE :: ShowMesh_") .GT. 0, &
          "Display: header line")
END BLOCK

! Test 2: code
BLOCK
  INTEGER(I4B) :: icode
  icode = FindLine(lines, n, "code:  TYPE :: ShowMesh_")
  CALL OK(icode .GT. 0, "Display: code first line")
  CALL OK(lines(icode + 1) .EQ. "END TYPE ShowMesh_", &
          "Display: code last line")
END BLOCK

! Test 3: markdown data
BLOCK
  CALL OK(FindLine(lines, n, "md frontmatter:title: ShowMesh_") .GT. 0, &
          "Display: frontmatter")
  CALL OK(FindLine(lines, n, "md content:Mesh to show") .GT. 0, &
          "Display: content")
END BLOCK

CONTAINS

! Displays utype to a scratch file and reads its lines back
SUBROUTINE DisplayLines(utype, buf, nline)
  TYPE(UserTypeData_), INTENT(IN) :: utype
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
