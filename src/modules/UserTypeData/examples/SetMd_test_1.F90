!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Set the markdown data of a user type
!
! SetMd copies a MarkdownData_ into the user type. GenerateMarkdownDocs
! writes the page `MdMesh_.md`, whose lines are read back.
!
! The tests check that:
!
! - the frontmatter of the markdown data opens the page,
! - the content of the markdown data replaces the h1 heading,
! - changing the markdown data after SetMd does not change the page.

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
TYPE(String) :: frontmatter, content
CHARACTER(80) :: lines(30)
INTEGER(I4B) :: n

CALL e%SetQuietMode(math%yes)

content = "MdMesh_"
CALL obj%SetName(content)

frontmatter = "title: MdMesh_"
content = "MdMesh_ keeps the mesh data."
CALL mdData%Initiate(frontmatter=frontmatter, content=content)
CALL obj%SetMd(mdData)

! change the source after SetMd; obj keeps its own copy
frontmatter = "title: Other_"
content = "Other text."
CALL mdData%Initiate(frontmatter=frontmatter, content=content)

CALL obj%GenerateMarkdownDocs()
CALL ReadLines("MdMesh_.md", lines, n)

! Test 1: frontmatter
BLOCK
  CALL OK(lines(1) .EQ. "---", "SetMd: opening line")
  CALL OK(lines(2) .EQ. "title: MdMesh_", "SetMd: frontmatter")
  CALL OK(lines(3) .EQ. "---", "SetMd: closing line")
END BLOCK

! Test 2: content instead of the h1 heading
BLOCK
  CALL OK(FindLine(lines, n, "MdMesh_ keeps the mesh data.") .GT. 3, &
          "SetMd: content")
  CALL OK(FindLine(lines, n, "# MdMesh_") .EQ. 0, "SetMd: no h1 heading")
END BLOCK

! Test 3: obj holds a copy
BLOCK
  CALL OK(FindLine(lines, n, "title: Other_") .EQ. 0, &
          "SetMd: copy of frontmatter")
  CALL OK(FindLine(lines, n, "Other text.") .EQ. 0, &
          "SetMd: copy of content")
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
