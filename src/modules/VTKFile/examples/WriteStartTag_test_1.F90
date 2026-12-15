!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Write start and end tags with WriteStartTag and WriteEndTag
!
! WriteStartTag writes a start tag, with or without attributes, on
! its own line. WriteEndTag writes the matching end tag. WriteStartTag
! adds the quotes around the attribute values.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
USE VTKFile_Class, ONLY: VTKFile_
USE VTKFile_Class, ONLY: VTK_ASCII
USE VTKFile_Class, ONLY: VTK_UNSTRUCTUREDGRID
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./WriteStartTag_test_1.vtu"
TYPE(VTKFile_) :: obj

CALL e%SetQuietMode(math%yes)

CALL obj%InitiateVTKFile(filename=filename, mode="NEW", &
                         dataFormat=VTK_ASCII, &
                         dataStructureType=VTK_UNSTRUCTUREDGRID)

CALL obj%WriteStartTag(name=String("Outer"))
CALL obj%WriteStartTag(name=String("Inner"), &
                       attrNames=[String("a"), String("b")], &
                       attrValues=[String("1"), String("x")])
CALL obj%WriteEndTag(name=String("Inner"))
CALL obj%WriteEndTag(name=String("Outer"))
CALL obj%CLOSE()

! Test 1: start tag without attributes
BLOCK
  INTEGER(I4B) :: n
  n = FindLine(filename, '<Outer')
  CALL OK(GetLine(filename, n) .EQ. '<Outer>', &
          "WriteStartTag: no attributes")
END BLOCK

! Test 2: start tag with attributes
BLOCK
  INTEGER(I4B) :: n
  n = FindLine(filename, '<Inner')
  CALL OK(GetLine(filename, n) .EQ. '<Inner a="1" b="x">', &
          "WriteStartTag: with attributes")
END BLOCK

! Test 3: end tags come in the right order
BLOCK
  INTEGER(I4B) :: n1, n2, n3
  n1 = FindLine(filename, '<Inner')
  n2 = FindLine(filename, '</Inner>')
  n3 = FindLine(filename, '</Outer>')
  CALL OK(GetLine(filename, n2) .EQ. '</Inner>', "WriteEndTag: </Inner>")
  CALL OK(n2 .GT. n1 .AND. n3 .GT. n2, "WriteEndTag: order")
END BLOCK

CALL obj%DEALLOCATE(delete=math%yes)

CONTAINS

! Return the number of the first line that contains key; 0 if none.
FUNCTION FindLine(fname, key) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: fname
  !! file name
  CHARACTER(*), INTENT(IN) :: key
  !! text to look for
  INTEGER(I4B) :: ans
  !! line number
  CHARACTER(4096) :: aline
  CHARACTER(256) :: iomsg
  INTEGER(I4B) :: unitNo, iostat, lineNo

  ans = 0
  lineNo = 0
  OPEN (NEWUNIT=unitNo, FILE=fname, STATUS="OLD", ACTION="READ")
  readLoop: DO
    READ (unitNo, "(A)", IOSTAT=iostat, IOMSG=iomsg) aline
    IF (iostat .NE. 0) EXIT readLoop
    lineNo = lineNo + 1
    IF (INDEX(aline, key) .GT. 0) THEN
      ans = lineNo
      EXIT readLoop
    END IF
  END DO readLoop
  CLOSE (unitNo)
END FUNCTION FindLine

! Return line lineNo of a file, without leading blanks.
FUNCTION GetLine(fname, lineNo) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: fname
  !! file name
  INTEGER(I4B), INTENT(IN) :: lineNo
  !! line number
  CHARACTER(4096) :: ans
  !! the line
  INTEGER(I4B) :: unitNo, ii

  ans = ""
  OPEN (NEWUNIT=unitNo, FILE=fname, STATUS="OLD", ACTION="READ")
  DO ii = 1, lineNo
    READ (unitNo, "(A)") ans
  END DO
  CLOSE (unitNo)
  ans = ADJUSTL(ans)
END FUNCTION GetLine

END PROGRAM main
