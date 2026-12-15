!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Start and end tags of an element have the same indent
!
! WriteStartTag increases the indent by 2 and WriteEndTag decreases it
! by 2. So an end tag lines up with its start tag, and two elements of
! the same level have the same indent.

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

CHARACTER(*), PARAMETER :: filename = "./WriteStartTag_test_2.vtu"
TYPE(VTKFile_) :: obj

CALL e%SetQuietMode(math%yes)

CALL obj%InitiateVTKFile(filename=filename, mode="NEW", &
                         dataFormat=VTK_ASCII, &
                         dataStructureType=VTK_UNSTRUCTUREDGRID)
CALL obj%WriteStartTag(name=String("Outer"))
CALL obj%WriteStartTag(name=String("Inner"))
CALL obj%WriteEndTag(name=String("Inner"))
CALL obj%WriteEndTag(name=String("Outer"))
CALL obj%WriteStartTag(name=String("Next"))
CALL obj%WriteEndTag(name=String("Next"))
CALL obj%CLOSE()

! Test 1: nested elements
CALL OK(GetIndent("<Outer>") .EQ. 4, "WriteStartTag: indent of <Outer>")
CALL OK(GetIndent("<Inner>") .EQ. 6, "WriteStartTag: indent of <Inner>")
CALL OK(GetIndent("</Inner>") .EQ. 6, "WriteEndTag: indent of </Inner>")
CALL OK(GetIndent("</Outer>") .EQ. 4, "WriteEndTag: indent of </Outer>")

! Test 2: the next element has the indent of the first one
CALL OK(GetIndent("<Next>") .EQ. 4, "WriteStartTag: indent of <Next>")
CALL OK(GetIndent("</Next>") .EQ. 4, "WriteEndTag: indent of </Next>")

! Test 3: the end tags that CLOSE writes
CALL OK(GetIndent("<UnstructuredGrid>") .EQ. 2, &
        "InitiateVTKFile: indent of <UnstructuredGrid>")
CALL OK(GetIndent("</UnstructuredGrid>") .EQ. 2, &
        "CLOSE: indent of </UnstructuredGrid>")
CALL OK(GetIndent("</VTKFile>") .EQ. 0, "CLOSE: indent of </VTKFile>")

CALL obj%DEALLOCATE(delete=math%yes)

CONTAINS

! Return the number of blanks before key in the file; -1 if there is
! no line with key.
FUNCTION GetIndent(key) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: key
  !! text to look for
  INTEGER(I4B) :: ans
  !! number of blanks before key
  CHARACTER(4096) :: aline
  CHARACTER(256) :: iomsg
  INTEGER(I4B) :: unitNo, iostat

  ans = -1
  OPEN (NEWUNIT=unitNo, FILE=filename, STATUS="OLD", ACTION="READ")
  readLoop: DO
    READ (unitNo, "(A)", IOSTAT=iostat, IOMSG=iomsg) aline
    IF (iostat .NE. 0) EXIT readLoop
    IF (INDEX(aline, key) .GT. 0) THEN
      ans = INDEX(aline, key) - 1
      EXIT readLoop
    END IF
  END DO readLoop
  CLOSE (unitNo)
END FUNCTION GetIndent

END PROGRAM main
