!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: ParseLine1 sets the header line of a user type
!
! ParseLine1 reads the header line of a user type. It also sets the
! header line, so SetHeaderLine need not be called. The header line
! starts the Fields and Methods code blocks of GenerateMarkdownDocs.
!
! The type has one field and one method. GenerateMarkdownDocs writes
! `HeadMesh_.md` in the current directory. Its lines are read back,
! then the file is deleted.
!
! The tests check that:
!
! - the line after the first `fortran` fence is the header line,
! - the line before the method is the header line,
! - leading blanks of the header line are removed.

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

! The header line has leading blanks, as in a module file
aline = "  TYPE, EXTENDS(Parent_) :: HeadMesh_"
CALL obj%ParseLine1(aline)

aline = "title: HeadMesh_"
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
CALL ReadLines("HeadMesh_.md", lines, n)

! Test 1: fields code block starts with the header line
BLOCK
  INTEGER(I4B) :: ifence
  ifence = FindLine(lines, n, "```fortran")
  CALL OK(ifence .GT. 0, "fields: opening fence")
  CALL OK(lines(ifence + 1) .EQ. &
          "TYPE, EXTENDS(Parent_) :: HeadMesh_", &
          "fields: header line")
END BLOCK

! Test 2: methods code block starts with the header line
BLOCK
  INTEGER(I4B) :: imethod
  imethod = FindLine(lines, n, "PROCEDURE :: Display")
  CALL OK(imethod .GT. 2, "methods: method")
  CALL OK(lines(imethod - 1) .EQ. &
          "TYPE, EXTENDS(Parent_) :: HeadMesh_", &
          "methods: header line")
  CALL OK(lines(imethod - 2) .EQ. "```fortran", &
          "methods: opening fence")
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
