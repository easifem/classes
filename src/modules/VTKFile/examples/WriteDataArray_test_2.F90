!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Write data arrays in binary format with WriteDataArray
!
! With dataFormat=VTK_BINARY, WriteDataArray writes the data inline,
! base64-encoded. The encoded bytes are a 4-byte header with the
! number of data bytes, then the data. This test assumes a
! little-endian machine.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
USE VTKFile_Class, ONLY: VTKFile_
USE VTKFile_Class, ONLY: VTK_BINARY
USE VTKFile_Class, ONLY: VTK_UNSTRUCTUREDGRID
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./WriteDataArray_test_2.vtu"
TYPE(VTKFile_) :: obj

CALL e%SetQuietMode(math%yes)

CALL obj%InitiateVTKFile(filename=filename, mode="NEW", &
                         dataFormat=VTK_BINARY, &
                         dataStructureType=VTK_UNSTRUCTUREDGRID)
CALL obj%WriteDataArray(name=String("ids"), x=[1_I4B, 2_I4B, 3_I4B])
CALL obj%WriteDataArray(name=String("p"), x=[1.0_DFP])
CALL obj%CLOSE()

! Test 1: INTEGER(I4B) data, 12 bytes [12, 1, 2, 3]
BLOCK
  INTEGER(I4B) :: n

  n = FindLine(filename, 'Name="ids"')
  CALL OK(AttrValue(GetLine(filename, n), "format") .EQ. "binary", &
          "WriteDataArray (binary): format")
  CALL OK(GetLine(filename, n + 1) .EQ. "DAAAAAEAAAACAAAAAwAAAA==", &
          "WriteDataArray (binary, Int32): base64 data")
END BLOCK

! Test 2: REAL(DFP) data, 8 bytes [8, 1.0]
BLOCK
  INTEGER(I4B) :: n

  n = FindLine(filename, 'Name="p"')
  CALL OK(GetLine(filename, n + 1) .EQ. "CAAAAAAAAAAAAPA/", &
          "WriteDataArray (binary, Float64): base64 data")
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
