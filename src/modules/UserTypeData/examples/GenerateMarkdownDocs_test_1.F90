!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Generate the markdown page of a user type
!
! A UserTypeData_ is built by hand: header line, frontmatter, one
! field and one method. GenerateMarkdownDocs writes the file
! `DocsMesh_.md` (the name of the type plus `.md`) in the current
! directory. Its lines are read back, then the file is deleted.
!
! The tests check that the page has:
!
! - the frontmatter between two `---` lines,
! - an h1 heading with the type name, as the content is empty,
! - a `Fields` section with the header line, the field and its doc,
! - a `Methods` section with the method and its doc,
! - `END TYPE DocsMesh_` and a closing fence after each section.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE MarkdownData_Class, ONLY: MarkdownData_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
USE UserTypeData_Class, ONLY: UserTypeData_
USE UserTypeData_Class, ONLY: UserTypeEntry_
IMPLICIT NONE

TYPE(UserTypeData_) :: obj
TYPE(UserTypeEntry_), TARGET :: field, method
TYPE(MarkdownData_) :: mdData
TYPE(String) :: aline, content
CHARACTER(80) :: lines(40)
INTEGER(I4B) :: n

CALL e%SetQuietMode(math%yes)

aline = "TYPE :: DocsMesh_"
CALL obj%ParseLine1(aline)
CALL obj%SetHeaderLine(aline)

aline = "title: DocsMesh_"
content = ""
CALL mdData%Initiate(frontmatter=aline, content=content)
CALL obj%SetMd(mdData)

aline = "INTEGER(I4B) :: nsd"
CALL field%SetName(aline)
aline = "!! spatial dimension"
CALL field%SetDoc(aline)
CALL obj%AllocateFields(1)
CALL obj%SetFieldPointer(indx=1, val=field)

aline = "PROCEDURE :: Display"
CALL method%SetName(aline)
aline = "!! display the mesh"
CALL method%SetDoc(aline)
CALL obj%AllocateMethods(1)
CALL obj%SetMethodPointer(indx=1, val=method)

CALL obj%GenerateMarkdownDocs()
CALL ReadLines("DocsMesh_.md", lines, n)

! Test 1: frontmatter
BLOCK
  CALL OK(lines(1) .EQ. "---", "frontmatter: opening line")
  CALL OK(lines(2) .EQ. "title: DocsMesh_", "frontmatter: text")
  CALL OK(lines(3) .EQ. "---", "frontmatter: closing line")
END BLOCK

! Test 2: h1 heading with the type name
BLOCK
  CALL OK(FindLine(lines, n, "# DocsMesh_") .GT. 3, "h1 heading")
END BLOCK

! Test 3: fields section
BLOCK
  INTEGER(I4B) :: ih, ifence, iline, ifield, idoc, iend
  ih = FindLine(lines, n, "## Fields")
  ifence = FindLine(lines, n, "```fortran")
  iline = FindLine(lines, n, "TYPE :: DocsMesh_")
  ifield = FindLine(lines, n, "INTEGER(I4B) :: nsd")
  idoc = FindLine(lines, n, "!! spatial dimension")
  iend = FindLine(lines, n, "END TYPE DocsMesh_")
  CALL OK(ih .GT. 0, "fields: heading")
  CALL OK(ifence .GT. ih, "fields: opening fence")
  CALL OK(iline .EQ. ifence + 1, "fields: header line")
  CALL OK(ifield .EQ. iline + 1, "fields: field")
  CALL OK(idoc .EQ. ifield + 1, "fields: doc")
  CALL OK(iend .EQ. idoc + 1, "fields: END TYPE")
  CALL OK(lines(iend + 1) .EQ. "```", "fields: closing fence")
END BLOCK

! Test 4: methods section
BLOCK
  INTEGER(I4B) :: ih, imethod, idoc
  ih = FindLine(lines, n, "## Methods")
  imethod = FindLine(lines, n, "PROCEDURE :: Display")
  idoc = FindLine(lines, n, "!! display the mesh")
  CALL OK(ih .GT. FindLine(lines, n, "## Fields"), "methods: heading")
  CALL OK(imethod .GT. ih, "methods: method")
  CALL OK(idoc .EQ. imethod + 1, "methods: doc")
  CALL OK(lines(idoc + 1) .EQ. "END TYPE DocsMesh_", "methods: END TYPE")
  CALL OK(lines(idoc + 2) .EQ. "```", "methods: closing fence")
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
