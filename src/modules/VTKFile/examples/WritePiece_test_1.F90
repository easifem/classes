!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Write Piece elements with WritePiece
!
! WritePiece writes the start tag of a Piece. Its arguments depend on
! the data structure: nPoints and nCells for an UnstructuredGrid;
! nPoints, nVerts, nLines, nStrips and nPolys for PolyData; extent
! for a structured data set. WritePiece without arguments writes the
! end tag.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE VTKFile_Class, ONLY: VTKFile_
USE VTKFile_Class, ONLY: VTK_ASCII
USE VTKFile_Class, ONLY: VTK_POLYDATA
USE VTKFile_Class, ONLY: VTK_STRUCTUREDGRID
USE VTKFile_Class, ONLY: VTK_UNSTRUCTUREDGRID
IMPLICIT NONE

CHARACTER(*), PARAMETER :: file1 = "./WritePiece_test_1a.vtu"
CHARACTER(*), PARAMETER :: file2 = "./WritePiece_test_1b.vtp"
CHARACTER(*), PARAMETER :: file3 = "./WritePiece_test_1c.vts"
TYPE(VTKFile_) :: obj
CHARACTER(256) :: aval

CALL e%SetQuietMode(math%yes)

! Test 1: UnstructuredGrid, nPoints and nCells
BLOCK
  INTEGER(I4B) :: n1, n2, ival
  CHARACTER(4096) :: aline

  CALL obj%InitiateVTKFile(filename=file1, mode="NEW", &
                           dataFormat=VTK_ASCII, &
                           dataStructureType=VTK_UNSTRUCTUREDGRID)
  CALL obj%WritePiece(nPoints=9, nCells=4)
  CALL obj%WritePiece()
  CALL obj%CLOSE()

  n1 = FindLine(file1, '<Piece ')
  n2 = FindLine(file1, '</Piece>')
  CALL OK(n1 .GT. 0 .AND. n2 .GT. n1, &
          "WritePiece (UnstructuredGrid): start and end tag")
  aline = GetLine(file1, n1)
  aval = AttrValue(aline, "NumberOfPoints")
  READ (aval, *) ival
  CALL OK(ival .EQ. 9, "WritePiece (UnstructuredGrid): NumberOfPoints")
  aval = AttrValue(aline, "NumberOfCells")
  READ (aval, *) ival
  CALL OK(ival .EQ. 4, "WritePiece (UnstructuredGrid): NumberOfCells")
  CALL obj%DEALLOCATE(delete=math%yes)
END BLOCK

! Test 2: PolyData, five counts
BLOCK
  INTEGER(I4B) :: ival(5)
  CHARACTER(4096) :: aline

  CALL obj%InitiateVTKFile(filename=file2, mode="NEW", &
                           dataFormat=VTK_ASCII, &
                           dataStructureType=VTK_POLYDATA)
  CALL obj%WritePiece(nPoints=5, nVerts=4, nLines=3, nStrips=2, &
                      nPolys=1)
  CALL obj%WritePiece()
  CALL obj%CLOSE()

  aline = GetLine(file2, FindLine(file2, '<Piece '))
  aval = AttrValue(aline, "NumberOfPoints")
  READ (aval, *) ival(1)
  aval = AttrValue(aline, "NumberOfVerts")
  READ (aval, *) ival(2)
  aval = AttrValue(aline, "NumberOfLines")
  READ (aval, *) ival(3)
  aval = AttrValue(aline, "NumberOfStrips")
  READ (aval, *) ival(4)
  aval = AttrValue(aline, "NumberOfPolys")
  READ (aval, *) ival(5)
  CALL OK(ALL(ival .EQ. [5, 4, 3, 2, 1]), "WritePiece (PolyData): counts")
  CALL obj%DEALLOCATE(delete=math%yes)
END BLOCK

! Test 3: StructuredGrid, extent
BLOCK
  INTEGER(I4B) :: ext(6)
  CHARACTER(4096) :: aline

  CALL obj%InitiateVTKFile(filename=file3, mode="NEW", &
                           dataFormat=VTK_ASCII, &
                           dataStructureType=VTK_STRUCTUREDGRID, &
                           WholeExtent=[0, 2, 0, 2, 0, 0])
  CALL obj%WritePiece(extent=[0, 2, 0, 2, 0, 0])
  CALL obj%WritePiece()
  CALL obj%CLOSE()

  aline = GetLine(file3, FindLine(file3, '<Piece '))
  aval = AttrValue(aline, "Extent")
  READ (aval, *) ext
  CALL OK(ALL(ext .EQ. [0, 2, 0, 2, 0, 0]), &
          "WritePiece (StructuredGrid): Extent")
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
