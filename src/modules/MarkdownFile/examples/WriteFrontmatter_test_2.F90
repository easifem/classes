!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Write a frontmatter with missing or indented separators
!
! WriteFrontmatter writes a closed block in all cases. The tests check:
!
! - a frontmatter without the closing `---`,
! - a frontmatter without the opening `---`,
! - blanks before the opening `---`,
! - blanks and empty lines around both `---` lines,
! - a frontmatter that is only `---`,
! - the indentation of a text without `---`,
! - a frontmatter of blanks and empty lines, which writes nothing.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: CHAR_LF
USE GlobalData, ONLY: I4B
USE MarkdownFile_Class, ONLY: MarkdownFile_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "WriteFrontmatter_test_2.md"
CHARACTER(*), PARAMETER :: title = "title: Mesh"
CHARACTER(80) :: lines(10)
INTEGER(I4B) :: n

CALL e%SetQuietMode(math%yes)

! Test 1: the closing separator is missing
BLOCK
  CALL WriteAndRead("---"//CHAR_LF//title)
  CALL CheckTitleBlock("no closing")
END BLOCK

! Test 2: the opening separator is missing
BLOCK
  CALL WriteAndRead(title//CHAR_LF//"---")
  CALL CheckTitleBlock("no opening")
END BLOCK

! Test 3: blanks before the opening separator
BLOCK
  CALL WriteAndRead("  ---"//CHAR_LF//title//CHAR_LF//"---")
  CALL CheckTitleBlock("blanks before opening")
END BLOCK

! Test 4: blanks and empty lines around both separators
BLOCK
  CALL WriteAndRead(CHAR_LF//" --- "//CHAR_LF//title//CHAR_LF// &
                    "  --- "//CHAR_LF//CHAR_LF)
  CALL CheckTitleBlock("blanks around both")
END BLOCK

! Test 5: only one separator gives an empty closed block
BLOCK
  CALL WriteAndRead("---")
  CALL OK(n .EQ. 2, "only separator: two lines")
  CALL OK(ALL(lines(1:2) .EQ. "---"), "only separator: closed block")
END BLOCK

! Test 6: the indentation of a text without separators is kept
BLOCK
  CALL WriteAndRead("  a: 1"//CHAR_LF//"  b: 2")
  CALL OK(n .EQ. 4, "indented text: four lines")
  CALL OK(lines(2) .EQ. "  a: 1", "indented text: first line")
  CALL OK(lines(3) .EQ. "  b: 2", "indented text: second line")
END BLOCK

! Test 7: blanks and empty lines write nothing
BLOCK
  CALL WriteAndRead("  "//CHAR_LF//" ")
  CALL OK(n .EQ. 0, "blank text: no lines")
END BLOCK

CONTAINS

! Checks that the file is the title between two separators
SUBROUTINE CheckTitleBlock(msg)
  CHARACTER(*), INTENT(IN) :: msg

  CALL OK(n .EQ. 3, msg//": three lines")
  CALL OK(lines(1) .EQ. "---", msg//": opening line")
  CALL OK(lines(2) .EQ. title, msg//": frontmatter")
  CALL OK(lines(3) .EQ. "---", msg//": closing line")
END SUBROUTINE CheckTitleBlock

! Writes the frontmatter to a file, reads its lines, deletes the file
SUBROUTINE WriteAndRead(text)
  CHARACTER(*), INTENT(IN) :: text
  TYPE(MarkdownFile_) :: md
  TYPE(String) :: val
  CHARACTER(80) :: line, msg
  INTEGER(I4B) :: iunit, ios

  val = text
  CALL md%Initiate(filename=filename, status="REPLACE", action="WRITE")
  CALL md%OPEN()
  CALL md%WriteFrontmatter(val=val)
  CALL md%DEALLOCATE()

  lines = ""
  n = 0
  OPEN (NEWUNIT=iunit, FILE=filename, STATUS="OLD", ACTION="READ")
  readLoop: DO
    READ (iunit, "(A)", IOSTAT=ios, IOMSG=msg) line
    IF (ios .NE. 0) EXIT readLoop
    n = n + 1
    IF (n .LE. SIZE(lines)) lines(n) = line
  END DO readLoop
  CLOSE (iunit, STATUS="DELETE")
END SUBROUTINE WriteAndRead

END PROGRAM main
