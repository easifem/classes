!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Write Piece elements of parallel image data
!
! A parallel image data file (.pvti) lists the files that hold the
! pieces. WritePiece(extent, srcFileName) writes one Piece tag with the
! attributes Extent and Source. WritePiece() writes the end tag.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE VTKFile_Class, ONLY: PARALLEL_VTK_IMAGEDATA
USE VTKFile_Class, ONLY: VTK_ASCII
USE VTKFile_Class, ONLY: VTKFile_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: file1 = "./WritePiece_test_2.pvti"
CHARACTER(*), PARAMETER :: key = ' Extent="'
TYPE(VTKFile_) :: obj
CHARACTER(4096) :: aline
CHARACTER(256) :: iomsg
INTEGER(I4B) :: unitNo, iostat, i1, i2, nPiece, ext(6, 2)
LOGICAL :: isSource(2)

CALL e%SetQuietMode(math%yes)

! Write a file with two pieces
CALL obj%InitiateVTKFile(filename=file1, mode="NEW", &
                         dataFormat=VTK_ASCII, &
                         dataStructureType=PARALLEL_VTK_IMAGEDATA, &
                         WholeExtent=[0, 2, 0, 1, 0, 1])
CALL obj%WritePiece(extent=[0, 1, 0, 1, 0, 1], srcFileName="p0.vti")
CALL obj%WritePiece()
CALL obj%WritePiece(extent=[1, 2, 0, 1, 0, 1], srcFileName="p1.vti")
CALL obj%WritePiece()
CALL obj%CLOSE()

! Read the Piece tags
ext = -1
isSource = .FALSE.
nPiece = 0
OPEN (NEWUNIT=unitNo, FILE=file1, STATUS="OLD", ACTION="READ")
readLoop: DO
  READ (unitNo, "(A)", IOSTAT=iostat, IOMSG=iomsg) aline
  IF (iostat .NE. 0) EXIT readLoop
  IF (INDEX(aline, "<Piece ") .EQ. 0) CYCLE readLoop
  nPiece = nPiece + 1
  IF (nPiece .GT. 2) EXIT readLoop

  i1 = INDEX(aline, key)
  IF (i1 .GT. 0) THEN
    i1 = i1 + LEN(key)
    i2 = i1 + INDEX(aline(i1:), '"') - 2
    READ (aline(i1:i2), *) ext(:, nPiece)
  END IF

  IF (nPiece .EQ. 1) isSource(1) = INDEX(aline, ' Source="p0.vti"') .GT. 0
  IF (nPiece .EQ. 2) isSource(2) = INDEX(aline, ' Source="p1.vti"') .GT. 0
END DO readLoop
CLOSE (unitNo)

! Test 1: both pieces are in the file
CALL OK(nPiece .EQ. 2, "WritePiece (PImageData): two pieces")

! Test 2: the attribute Extent
CALL OK(ALL(ext(:, 1) .EQ. [0, 1, 0, 1, 0, 1]), &
        "WritePiece (PImageData): Extent of piece 1")
CALL OK(ALL(ext(:, 2) .EQ. [1, 2, 0, 1, 0, 1]), &
        "WritePiece (PImageData): Extent of piece 2")

! Test 3: the attribute Source
CALL OK(ALL(isSource), "WritePiece (PImageData): Source")

CALL obj%DEALLOCATE(delete=math%yes)

END PROGRAM main
