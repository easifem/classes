!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Write a DataArray element with WriteDataArrayTag
!
! WriteDataArrayTag writes a DataArray element with the attributes
! type, NumberOfComponents, Name and format, and the given content.
! With isTuples=.TRUE. the second attribute is NumberOfTuples. With
! isOffset=.TRUE. it writes a self-closing tag with the current
! offset instead of the content; this is used in appended format.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
USE VTKFile_Class, ONLY: VTKFile_
USE VTKFile_Class, ONLY: VTK_APPENDED
USE VTKFile_Class, ONLY: VTK_ASCII
USE VTKFile_Class, ONLY: VTK_UNSTRUCTUREDGRID
IMPLICIT NONE

CHARACTER(*), PARAMETER :: file1 = "./WriteDataArrayTag_test_1a.vtu"
CHARACTER(*), PARAMETER :: file2 = "./WriteDataArrayTag_test_1b.vtu"
TYPE(VTKFile_) :: obj

CALL e%SetQuietMode(math%yes)

CALL obj%InitiateVTKFile(filename=file1, mode="NEW", &
                         dataFormat=VTK_ASCII, &
                         dataStructureType=VTK_UNSTRUCTUREDGRID)
CALL obj%WriteDataArrayTag(dataType=String("Float64"), &
                           name=String("p"), numberOfComponents=2, &
                           content=String("1.0 2.0"))
CALL obj%WriteDataArrayTag(dataType=String("Int32"), &
                           name=String("q"), numberOfComponents=1, &
                           content=String("5"), isTuples=math%yes)
CALL obj%CLOSE()

! Test 1: attributes and content of a DataArray
BLOCK
  INTEGER(I4B) :: n
  CHARACTER(4096) :: aline

  n = FindLine(file1, 'Name="p"')
  aline = GetLine(file1, n)
  CALL OK(aline(1:11) .EQ. '<DataArray ', &
          "WriteDataArrayTag: DataArray tag")
  CALL OK(AttrValue(aline, "type") .EQ. "Float64", &
          "WriteDataArrayTag: type")
  CALL OK(AttrValue(aline, "NumberOfComponents") .EQ. "2", &
          "WriteDataArrayTag: NumberOfComponents")
  CALL OK(AttrValue(aline, "format") .EQ. "ascii", &
          "WriteDataArrayTag: format")
  CALL OK(GetLine(file1, n + 1) .EQ. "1.0 2.0", &
          "WriteDataArrayTag: content")
  CALL OK(GetLine(file1, n + 2) .EQ. "</DataArray>", &
          "WriteDataArrayTag: end tag")
END BLOCK

! Test 2: isTuples=.TRUE. writes NumberOfTuples
BLOCK
  CHARACTER(4096) :: aline

  aline = GetLine(file1, FindLine(file1, 'Name="q"'))
  CALL OK(AttrValue(aline, "NumberOfTuples") .EQ. "1", &
          "WriteDataArrayTag(isTuples): NumberOfTuples")
  CALL OK(INDEX(aline, "NumberOfComponents") .EQ. 0, &
          "WriteDataArrayTag(isTuples): no NumberOfComponents")
END BLOCK

CALL obj%DEALLOCATE(delete=math%yes)

! Test 3: isOffset=.TRUE. writes a self-closing tag with the offset
BLOCK
  CHARACTER(4096) :: aline

  CALL obj%InitiateVTKFile(filename=file2, mode="NEW", &
                           dataFormat=VTK_APPENDED, &
                           dataStructureType=VTK_UNSTRUCTUREDGRID)
  CALL obj%WriteDataArrayTag(dataType=String("Float64"), &
                             name=String("r"), numberOfComponents=1, &
                             isOffset=math%yes)
  CALL obj%CLOSE()

  aline = GetLine(file2, FindLine(file2, 'Name="r"'))
  CALL OK(AttrValue(aline, "format") .EQ. "appended", &
          "WriteDataArrayTag(isOffset): format")
  CALL OK(AttrValue(aline, "offset") .EQ. "0", &
          "WriteDataArrayTag(isOffset): offset")
  CALL OK(INDEX(aline, "/>") .GT. 0, &
          "WriteDataArrayTag(isOffset): self-closing tag")
  CALL obj%DEALLOCATE(delete=math%yes)
END BLOCK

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

! Return the value of attribute name in aline, without the quotes
! and without leading or trailing blanks.
FUNCTION AttrValue(aline, name) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: aline
  !! a line with a tag
  CHARACTER(*), INTENT(IN) :: name
  !! attribute name
  CHARACTER(256) :: ans
  !! attribute value
  INTEGER(I4B) :: i1, i2

  ans = ""
  i1 = INDEX(aline, " "//name//'="')
  IF (i1 .EQ. 0) RETURN
  i1 = i1 + LEN(name) + 3
  i2 = INDEX(aline(i1:), '"')
  IF (i2 .LE. 1) RETURN
  ans = ADJUSTL(aline(i1:i1 + i2 - 2))
END FUNCTION AttrValue

END PROGRAM main
