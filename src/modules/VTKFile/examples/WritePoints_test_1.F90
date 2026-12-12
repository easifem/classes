!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Write point coordinates with WritePoints
!
! For an UnstructuredGrid, StructuredGrid or PolyData, WritePoints
! writes a Points element with one DataArray named "Points" with
! three components. The coordinates are given as x, y and z, or as
! one array x(3, nPoints). For a RectilinearGrid it writes a
! Coordinates element with three DataArrays X, Y and Z.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE VTKFile_Class, ONLY: VTKFile_
USE VTKFile_Class, ONLY: VTK_ASCII
USE VTKFile_Class, ONLY: VTK_RECTILINEARGRID
USE VTKFile_Class, ONLY: VTK_UNSTRUCTUREDGRID
IMPLICIT NONE

CHARACTER(*), PARAMETER :: file1 = "./WritePoints_test_1a.vtu"
CHARACTER(*), PARAMETER :: file2 = "./WritePoints_test_1b.vtu"
CHARACTER(*), PARAMETER :: file3 = "./WritePoints_test_1c.vtr"
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), PARAMETER :: expected(6) = [0.0_DFP, 0.0_DFP, 0.0_DFP, &
                                       1.0_DFP, 2.0_DFP, 3.0_DFP]
TYPE(VTKFile_) :: obj
CHARACTER(4096) :: aval

CALL e%SetQuietMode(math%yes)

! Test 1: UnstructuredGrid, coordinates as x, y and z
BLOCK
  INTEGER(I4B) :: n0, n1, n2
  REAL(DFP) :: rval(6)
  CHARACTER(4096) :: aline

  CALL obj%InitiateVTKFile(filename=file1, mode="NEW", &
                           dataFormat=VTK_ASCII, &
                           dataStructureType=VTK_UNSTRUCTUREDGRID)
  CALL obj%WritePoints(x=[0.0_DFP, 1.0_DFP], y=[0.0_DFP, 2.0_DFP], &
                       z=[0.0_DFP, 3.0_DFP])
  CALL obj%CLOSE()

  n0 = FindLine(file1, '<Points>')
  n1 = FindLine(file1, 'Name="Points"')
  n2 = FindLine(file1, '</Points>')
  CALL OK(ALL([n1, n2] .GT. [n0, n1]) .AND. n0 .GT. 0, &
          "WritePoints (x, y, z): Points element")
  aline = GetLine(file1, n1)
  CALL OK(AttrValue(aline, "NumberOfComponents") .EQ. "3", &
          "WritePoints (x, y, z): NumberOfComponents")
  aval = GetLine(file1, n1 + 1)
  READ (aval, *) rval
  CALL OK(ALL(ABS(rval - expected) .LT. tol), &
          "WritePoints (x, y, z): coordinates")
  CALL obj%DEALLOCATE(delete=math%yes)
END BLOCK

! Test 2: UnstructuredGrid, coordinates as x(3, nPoints)
BLOCK
  INTEGER(I4B) :: n1
  REAL(DFP) :: rval(6)

  CALL obj%InitiateVTKFile(filename=file2, mode="NEW", &
                           dataFormat=VTK_ASCII, &
                           dataStructureType=VTK_UNSTRUCTUREDGRID)
  CALL obj%WritePoints(x=RESHAPE(expected, [3, 2]))
  CALL obj%CLOSE()

  n1 = FindLine(file2, 'Name="Points"')
  CALL OK(AttrValue(GetLine(file2, n1), "NumberOfComponents") .EQ. "3", &
          "WritePoints (x(3, n)): NumberOfComponents")
  aval = GetLine(file2, n1 + 1)
  READ (aval, *) rval
  CALL OK(ALL(ABS(rval - expected) .LT. tol), &
          "WritePoints (x(3, n)): coordinates")
  CALL obj%DEALLOCATE(delete=math%yes)
END BLOCK

! Test 3: RectilinearGrid, one DataArray per direction
BLOCK
  INTEGER(I4B) :: n0, n1, n2, n3, n4
  REAL(DFP) :: rval(2)

  CALL obj%InitiateVTKFile(filename=file3, mode="NEW", &
                           dataFormat=VTK_ASCII, &
                           dataStructureType=VTK_RECTILINEARGRID, &
                           WholeExtent=[0, 1, 0, 1, 0, 1])
  CALL obj%WritePoints(x=[0.0_DFP, 1.0_DFP], y=[0.0_DFP, 2.0_DFP], &
                       z=[0.0_DFP, 3.0_DFP])
  CALL obj%CLOSE()

  n0 = FindLine(file3, '<Coordinates>')
  n1 = FindLine(file3, 'Name="X"')
  n2 = FindLine(file3, 'Name="Y"')
  n3 = FindLine(file3, 'Name="Z"')
  n4 = FindLine(file3, '</Coordinates>')
  CALL OK(ALL([n1, n2, n3, n4] .GT. [n0, n1, n2, n3]) .AND. &
          n0 .GT. 0, "WritePoints (RectilinearGrid): Coordinates element")
  aval = GetLine(file3, n2 + 1)
  READ (aval, *) rval
  CALL OK(ALL(ABS(rval - [0.0_DFP, 2.0_DFP]) .LT. tol), &
          "WritePoints (RectilinearGrid): Y coordinates")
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
