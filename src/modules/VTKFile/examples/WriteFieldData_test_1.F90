!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Write field data with WriteFieldData
!
! WriteFieldData with action "OPEN" or "CLOSE" writes the start or
! end tag of FieldData. WriteFieldData with name and a scalar x
! writes a DataArray with one tuple, for example the time of a
! time step.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
USE VTKFile_Class, ONLY: VTKFile_
USE VTKFile_Class, ONLY: VTK_ASCII
USE VTKFile_Class, ONLY: VTK_UNSTRUCTUREDGRID
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./WriteFieldData_test_1.vtu"
TYPE(VTKFile_) :: obj

CALL e%SetQuietMode(math%yes)

CALL obj%InitiateVTKFile(filename=filename, mode="NEW", &
                         dataFormat=VTK_ASCII, &
                         dataStructureType=VTK_UNSTRUCTUREDGRID)
CALL obj%WriteFieldData(action=String("Open"))
CALL obj%WriteFieldData(name=String("TIME"), x=1.5_DFP)
CALL obj%WriteFieldData(name=String("CYCLE"), x=7_I4B)
CALL obj%WriteFieldData(action=String("close"))
CALL obj%CLOSE()

! Test 1: FieldData element around the arrays
BLOCK
  INTEGER(I4B) :: n1, n2, n3

  n1 = FindLine(filename, '<FieldData>')
  n2 = FindLine(filename, 'Name="TIME"')
  n3 = FindLine(filename, '</FieldData>')
  CALL OK(n1 .GT. 0 .AND. n2 .GT. n1 .AND. n3 .GT. n2, &
          "WriteFieldData: FieldData element")
END BLOCK

! Test 2: a REAL(DFP) scalar
BLOCK
  INTEGER(I4B) :: n
  REAL(DFP) :: rval
  CHARACTER(4096) :: aline

  n = FindLine(filename, 'Name="TIME"')
  aline = GetLine(filename, n)
  CALL OK(AttrValue(aline, "type") .EQ. "Float64", &
          "WriteFieldData (REAL): type")
  CALL OK(AttrValue(aline, "NumberOfTuples") .EQ. "1", &
          "WriteFieldData (REAL): NumberOfTuples")
  aline = GetLine(filename, n + 1)
  READ (aline, *) rval
  CALL OK(ABS(rval - 1.5_DFP) .LT. 1.0E-10_DFP, &
          "WriteFieldData (REAL): value")
END BLOCK

! Test 3: an INTEGER(I4B) scalar
BLOCK
  INTEGER(I4B) :: n, ival
  CHARACTER(4096) :: aline

  n = FindLine(filename, 'Name="CYCLE"')
  CALL OK(AttrValue(GetLine(filename, n), "type") .EQ. "Int32", &
          "WriteFieldData (INTEGER): type")
  aline = GetLine(filename, n + 1)
  READ (aline, *) ival
  CALL OK(ival .EQ. 7, "WriteFieldData (INTEGER): value")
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
