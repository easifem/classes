!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Write a whole element with WriteTag
!
! WriteTag writes the start tag, the content and the end tag. The
! content goes on its own line between the two tags.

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

CHARACTER(*), PARAMETER :: filename = "./WriteTag_test_1.vtu"
TYPE(VTKFile_) :: obj

CALL e%SetQuietMode(math%yes)

CALL obj%InitiateVTKFile(filename=filename, mode="NEW", &
                         dataFormat=VTK_ASCII, &
                         dataStructureType=VTK_UNSTRUCTUREDGRID)

CALL obj%WriteTag(name=String("Note"), attrNames=[String("lang")], &
                  attrValues=[String('"en"')], &
                  content=String("hello world"))
CALL obj%CLOSE()

! Test 1: start tag, content and end tag on three lines
BLOCK
  INTEGER(I4B) :: n
  n = FindLine(filename, '<Note')
  CALL OK(GetLine(filename, n) .EQ. '<Note lang="en">', &
          "WriteTag: start tag")
  CALL OK(GetLine(filename, n + 1) .EQ. 'hello world', &
          "WriteTag: content")
  CALL OK(GetLine(filename, n + 2) .EQ. '</Note>', "WriteTag: end tag")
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
