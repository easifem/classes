!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Numbers in a Piece tag have no padding
!
! WritePiece writes the counts and the extent without blanks at the
! ends. One blank separates the six numbers of Extent. The attribute
! WholeExtent of the data structure tag has the same form.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE VTKFile_Class, ONLY: PARALLEL_VTK_IMAGEDATA
USE VTKFile_Class, ONLY: VTKFile_
USE VTKFile_Class, ONLY: VTK_ASCII
USE VTKFile_Class, ONLY: VTK_POLYDATA
USE VTKFile_Class, ONLY: VTK_STRUCTUREDGRID
USE VTKFile_Class, ONLY: VTK_UNSTRUCTUREDGRID
IMPLICIT NONE

CHARACTER(*), PARAMETER :: file1 = "./WritePiece_test_3a.vtu"
CHARACTER(*), PARAMETER :: file2 = "./WritePiece_test_3b.vtp"
CHARACTER(*), PARAMETER :: file3 = "./WritePiece_test_3c.vts"
CHARACTER(*), PARAMETER :: file4 = "./WritePiece_test_3d.pvti"
TYPE(VTKFile_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: UnstructuredGrid
CALL obj%InitiateVTKFile(filename=file1, mode="NEW", &
                         dataFormat=VTK_ASCII, &
                         dataStructureType=VTK_UNSTRUCTUREDGRID)
CALL obj%WritePiece(nPoints=9, nCells=4)
CALL obj%WritePiece()
CALL obj%CLOSE()
CALL OK(HasText(file1, '<Piece NumberOfPoints="9" NumberOfCells="4">'), &
        "WritePiece (UnstructuredGrid): no padding")
CALL obj%DEALLOCATE(delete=math%yes)

! Test 2: PolyData
CALL obj%InitiateVTKFile(filename=file2, mode="NEW", &
                         dataFormat=VTK_ASCII, &
                         dataStructureType=VTK_POLYDATA)
CALL obj%WritePiece(nPoints=15, nVerts=4, nLines=3, nStrips=2, nPolys=1)
CALL obj%WritePiece()
CALL obj%CLOSE()
CALL OK(HasText(file2, '<Piece NumberOfPoints="15" NumberOfVerts="4" '// &
                'NumberOfLines="3" NumberOfStrips="2" '// &
                'NumberOfPolys="1">'), &
        "WritePiece (PolyData): no padding")
CALL obj%DEALLOCATE(delete=math%yes)

! Test 3: StructuredGrid; the extent can be negative
CALL obj%InitiateVTKFile(filename=file3, mode="NEW", &
                         dataFormat=VTK_ASCII, &
                         dataStructureType=VTK_STRUCTUREDGRID, &
                         WholeExtent=[-1, 12, 0, 2, 0, 0])
CALL obj%WritePiece(extent=[-1, 12, 0, 2, 0, 0])
CALL obj%WritePiece()
CALL obj%CLOSE()
CALL OK(HasText(file3, ' WholeExtent="-1 12 0 2 0 0"'), &
        "WriteDataStructureTag (StructuredGrid): no padding")
CALL OK(HasText(file3, '<Piece Extent="-1 12 0 2 0 0">'), &
        "WritePiece (StructuredGrid): no padding")
CALL obj%DEALLOCATE(delete=math%yes)

! Test 4: parallel image data
CALL obj%InitiateVTKFile(filename=file4, mode="NEW", &
                         dataFormat=VTK_ASCII, &
                         dataStructureType=PARALLEL_VTK_IMAGEDATA, &
                         WholeExtent=[0, 2, 0, 1, 0, 1])
CALL obj%WritePiece(extent=[0, 1, 0, 1, 0, 1], srcFileName="p0.vti")
CALL obj%WritePiece()
CALL obj%CLOSE()
CALL OK(HasText(file4, ' WholeExtent="0 2 0 1 0 1"'), &
        "WriteDataStructureTag (PImageData): no padding")
CALL OK(HasText(file4, '<Piece Extent="0 1 0 1 0 1" Source="p0.vti">'), &
        "WritePiece (PImageData): no padding")
CALL obj%DEALLOCATE(delete=math%yes)

CONTAINS

! Return true if a line of the file has the given text.
FUNCTION HasText(fname, text) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: fname
  !! file name
  CHARACTER(*), INTENT(IN) :: text
  !! text to look for
  LOGICAL :: ans
  !! true if a line has the text
  CHARACTER(4096) :: aline
  CHARACTER(256) :: iomsg
  INTEGER(I4B) :: unitNo, iostat

  ans = .FALSE.
  OPEN (NEWUNIT=unitNo, FILE=fname, STATUS="OLD", ACTION="READ")
  readLoop: DO
    READ (unitNo, "(A)", IOSTAT=iostat, IOMSG=iomsg) aline
    IF (iostat .NE. 0) EXIT readLoop
    ans = INDEX(aline, text) .GT. 0
    IF (ans) EXIT readLoop
  END DO readLoop
  CLOSE (unitNo)
END FUNCTION HasText

END PROGRAM main
