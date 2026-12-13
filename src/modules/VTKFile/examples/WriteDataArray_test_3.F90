!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Write data arrays in base64 appended format
!
! The default dataFormat, VTK_BINARY_APPENDED, keeps the data in a
! scratch file. WriteDataArray writes a self-closing DataArray tag
! with the offset of the data. Close writes all data, base64-encoded,
! in the AppendedData element after an underscore. Each array takes
! 4*CEILING((4 + nByte)/3) characters, so the offsets are 0 and 24
! here. This test assumes a little-endian machine.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
USE VTKFile_Class, ONLY: VTKFile_
USE VTKFile_Class, ONLY: VTK_UNSTRUCTUREDGRID
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./WriteDataArray_test_3.vtu"
TYPE(VTKFile_) :: obj

CALL e%SetQuietMode(math%yes)

CALL obj%InitiateVTKFile(filename=filename, mode="NEW", &
                         dataStructureType=VTK_UNSTRUCTUREDGRID)
CALL obj%WriteDataArray(name=String("ids"), x=[1_I4B, 2_I4B, 3_I4B])
CALL obj%WriteDataArray(name=String("p"), x=[1.0_DFP])
CALL obj%CLOSE()

! Test 1: DataArray tags carry format and offset
BLOCK
  CHARACTER(4096) :: aline

  aline = GetLine(filename, FindLine(filename, 'Name="ids"'))
  CALL OK(AttrValue(aline, "format") .EQ. "appended", &
          "WriteDataArray (appended): format")
  CALL OK(AttrValue(aline, "offset") .EQ. "0", &
          "WriteDataArray (appended): offset of first array")
  aline = GetLine(filename, FindLine(filename, 'Name="p"'))
  CALL OK(AttrValue(aline, "offset") .EQ. "24", &
          "WriteDataArray (appended): offset of second array")
END BLOCK

! Test 2: AppendedData holds both arrays after an underscore
BLOCK
  INTEGER(I4B) :: n
  CHARACTER(4096) :: aline

  n = FindLine(filename, '<AppendedData ')
  CALL OK(AttrValue(GetLine(filename, n), "encoding") .EQ. "base64", &
          "WriteDataArray (appended): encoding")
  n = FindLine(filename, '_DAAA')
  aline = GetLine(filename, n)
  CALL OK(INDEX(aline, "_DAAAAAEAAAACAAAAAwAAAA==CAAAAAAAAAAAAPA/") &
          .EQ. 1, "WriteDataArray (appended): base64 data")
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
