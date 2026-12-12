!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Write data arrays in ASCII format with WriteDataArray
!
! WriteDataArray writes a DataArray element. The type attribute
! follows the kind of x. For a rank-1 array NumberOfComponents is 1
! unless numberOfComponents is given. For a rank-2 array it is
! SIZE(x, 1), and the values are written column by column. With x,
! y and z the routine writes one array with three components, in
! the order x(1), y(1), z(1), x(2), ...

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

CHARACTER(*), PARAMETER :: filename = "./WriteDataArray_test_1.vtu"
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
TYPE(VTKFile_) :: obj

CALL e%SetQuietMode(math%yes)

CALL obj%InitiateVTKFile(filename=filename, mode="NEW", &
                         dataFormat=VTK_ASCII, &
                         dataStructureType=VTK_UNSTRUCTUREDGRID)

CALL obj%WriteDataArray(name=String("ids"), x=[1_I4B, 2_I4B, 3_I4B])
CALL obj%WriteDataArray(name=String("p"), x=[0.5_DFP, 1.25_DFP])
CALL obj%WriteDataArray(name=String("v"), &
                        x=[1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP], &
                        numberOfComponents=2)
CALL obj%WriteDataArray(name=String("m"), &
                        x=RESHAPE([1.0_DFP, 2.0_DFP, 3.0_DFP, &
                                   4.0_DFP, 5.0_DFP, 6.0_DFP], [3, 2]))
CALL obj%WriteDataArray(name=String("xyz"), x=[1.0_DFP, 2.0_DFP], &
                        y=[3.0_DFP, 4.0_DFP], z=[5.0_DFP, 6.0_DFP])
CALL obj%CLOSE()

! Test 1: rank-1 INTEGER(I4B) array
BLOCK
  INTEGER(I4B) :: n, ival(3)
  CHARACTER(4096) :: aline

  n = FindLine(filename, 'Name="ids"')
  aline = GetLine(filename, n)
  CALL OK(AttrValue(aline, "type") .EQ. "Int32", &
          "WriteDataArray (Rank1, Int32): type")
  CALL OK(AttrValue(aline, "NumberOfComponents") .EQ. "1", &
          "WriteDataArray (Rank1, Int32): NumberOfComponents")
  CALL OK(AttrValue(aline, "format") .EQ. "ascii", &
          "WriteDataArray (Rank1, Int32): format")
  aline = GetLine(filename, n + 1)
  READ (aline, *) ival
  CALL OK(ALL(ival .EQ. [1, 2, 3]), "WriteDataArray (Rank1, Int32): data")
END BLOCK

! Test 2: rank-1 REAL(DFP) array
BLOCK
  INTEGER(I4B) :: n
  REAL(DFP) :: rval(2)
  CHARACTER(4096) :: aline

  n = FindLine(filename, 'Name="p"')
  aline = GetLine(filename, n)
  CALL OK(AttrValue(aline, "type") .EQ. "Float64", &
          "WriteDataArray (Rank1, Float64): type")
  aline = GetLine(filename, n + 1)
  READ (aline, *) rval
  CALL OK(ALL(ABS(rval - [0.5_DFP, 1.25_DFP]) .LT. tol), &
          "WriteDataArray (Rank1, Float64): data")
END BLOCK

! Test 3: numberOfComponents sets NumberOfComponents
BLOCK
  CHARACTER(4096) :: aline

  aline = GetLine(filename, FindLine(filename, 'Name="v"'))
  CALL OK(AttrValue(aline, "NumberOfComponents") .EQ. "2", &
          "WriteDataArray (numberOfComponents=2)")
END BLOCK

! Test 4: rank-2 array, NumberOfComponents is SIZE(x, 1)
BLOCK
  INTEGER(I4B) :: n
  REAL(DFP) :: rval(6)
  CHARACTER(4096) :: aline

  n = FindLine(filename, 'Name="m"')
  aline = GetLine(filename, n)
  CALL OK(AttrValue(aline, "NumberOfComponents") .EQ. "3", &
          "WriteDataArray (Rank2): NumberOfComponents")
  aline = GetLine(filename, n + 1)
  READ (aline, *) rval
  CALL OK(ALL(ABS(rval - [1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP, &
                          5.0_DFP, 6.0_DFP]) .LT. tol), &
          "WriteDataArray (Rank2): column order")
END BLOCK

! Test 5: x, y and z give one array with three components
BLOCK
  INTEGER(I4B) :: n
  REAL(DFP) :: rval(6)
  CHARACTER(4096) :: aline

  n = FindLine(filename, 'Name="xyz"')
  aline = GetLine(filename, n)
  CALL OK(AttrValue(aline, "NumberOfComponents") .EQ. "3", &
          "WriteDataArray (XYZ): NumberOfComponents")
  aline = GetLine(filename, n + 1)
  READ (aline, *) rval
  CALL OK(ALL(ABS(rval - [1.0_DFP, 3.0_DFP, 5.0_DFP, 2.0_DFP, &
                          4.0_DFP, 6.0_DFP]) .LT. tol), &
          "WriteDataArray (XYZ): interleaved data")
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
