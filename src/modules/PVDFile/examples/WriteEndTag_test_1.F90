!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: WriteEndTag restores the indent level of the start tag
!
! WriteStartTag raises the indent level by 2 and WriteEndTag lowers it
! by 2. So an end tag has the same indent as its start tag, and the
! tags after it are back at that level. This test reads the file back
! and counts the leading blanks of each tag.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE PVDFile_Class, ONLY: PVDFile_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./WriteEndTag_test_1.pvd"
TYPE(PVDFile_) :: obj

CALL e%SetQuietMode(math%yes)

CALL obj%InitiatePVDFile(filename=filename, mode="NEW")

CALL obj%WriteStartTag(name=String("Outer"))
CALL obj%WriteStartTag(name=String("Inner"))
CALL obj%WriteEndTag(name=String("Inner"))
CALL obj%WriteEndTag(name=String("Outer"))
CALL obj%WriteDataSetTag(currentTime=0.0_DFP, filename="a.vtu")
CALL obj%CLOSE()

! Test 1: nested tags, each end tag is aligned with its start tag
BLOCK
  CALL OK(GetIndent(filename, '<Outer>') .EQ. 4, "WriteStartTag: <Outer>")
  CALL OK(GetIndent(filename, '<Inner>') .EQ. 6, "WriteStartTag: <Inner>")
  CALL OK(GetIndent(filename, '</Inner>') .EQ. 6, "WriteEndTag: </Inner>")
  CALL OK(GetIndent(filename, '</Outer>') .EQ. 4, "WriteEndTag: </Outer>")
END BLOCK

! Test 2: a tag after the pair is back at the old level
BLOCK
  CALL OK(GetIndent(filename, '<DataSet') .EQ. 4, &
          "WriteEndTag: next tag is at the old level")
END BLOCK

! Test 3: Close aligns the end tags of the root tags
BLOCK
  CALL OK(GetIndent(filename, '<Collection>') .EQ. 2, &
          "WriteRootTag: <Collection>")
  CALL OK(GetIndent(filename, '</Collection>') .EQ. 2, &
          "Close: </Collection>")
  CALL OK(GetIndent(filename, '</VTKFile>') .EQ. 0, "Close: </VTKFile>")
END BLOCK

CALL obj%DEALLOCATE(delete=math%yes)

CONTAINS

! Return the number of blanks before key, on the first line that starts
! with key after its leading blanks; -1 if there is no such line.
FUNCTION GetIndent(fname, key) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: fname
  !! file name
  CHARACTER(*), INTENT(IN) :: key
  !! start of the tag to look for
  INTEGER(I4B) :: ans
  !! number of leading blanks
  CHARACTER(4096) :: aline
  CHARACTER(256) :: iomsg
  INTEGER(I4B) :: unitNo, iostat

  ans = -1
  OPEN (NEWUNIT=unitNo, FILE=fname, STATUS="OLD", ACTION="READ")
  readLoop: DO
    READ (unitNo, "(A)", IOSTAT=iostat, IOMSG=iomsg) aline
    IF (iostat .NE. 0) EXIT readLoop
    IF (INDEX(ADJUSTL(aline), key) .EQ. 1) THEN
      ans = INDEX(aline, key) - 1
      EXIT readLoop
    END IF
  END DO readLoop
  CLOSE (unitNo)
END FUNCTION GetIndent

END PROGRAM main
