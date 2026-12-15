!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: The data structure tags of parallel image data and poly data
!
! The tag PImageData has the attributes WholeExtent, GhostLevel, Origin
! and Spacing. It needs no meshdataFormat. The tag PPolyData has the
! attribute GhostLevel and a PPoints element.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE VTKFile_Class, ONLY: PARALLEL_VTK_IMAGEDATA
USE VTKFile_Class, ONLY: PARALLEL_VTK_POLYDATA
USE VTKFile_Class, ONLY: VTK_ASCII
USE VTKFile_Class, ONLY: VTKFile_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: file1 = &
                           "./WriteDataStructureTag_test_3a.pvti"
CHARACTER(*), PARAMETER :: file2 = &
                           "./WriteDataStructureTag_test_3b.pvtp"
TYPE(VTKFile_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: parallel image data
BLOCK
  CHARACTER(4096) :: aline

  CALL obj%InitiateVTKFile(filename=file1, mode="NEW", &
                           dataFormat=VTK_ASCII, &
                           dataStructureType=PARALLEL_VTK_IMAGEDATA, &
                           WholeExtent=[0, 4, 0, 3, 0, 2], &
                           Origin=[1.0_DFP, 2.0_DFP, 3.0_DFP], &
                           SPACING=[4.0_DFP, 5.0_DFP, 6.0_DFP])
  CALL obj%CLOSE()

  aline = GetLine(file1, "<PImageData ")
  CALL OK(LEN_TRIM(aline) .GT. 0, "WriteDataStructureTag: <PImageData>")
  CALL OK(HasAttr(aline, "WholeExtent", [0, 4, 0, 3, 0, 2]), &
          "WriteDataStructureTag: WholeExtent of PImageData")
  CALL OK(HasAttr(aline, "GhostLevel", [0]), &
          "WriteDataStructureTag: GhostLevel of PImageData")
  CALL OK(HasAttr(aline, "Origin", [1, 2, 3]), &
          "WriteDataStructureTag: Origin of PImageData")
  CALL OK(HasAttr(aline, "Spacing", [4, 5, 6]), &
          "WriteDataStructureTag: Spacing of PImageData")
  CALL obj%DEALLOCATE(delete=math%yes)
END BLOCK

! Test 2: parallel poly data
BLOCK
  CHARACTER(4096) :: aline

  CALL obj%InitiateVTKFile(filename=file2, mode="NEW", &
                           dataFormat=VTK_ASCII, &
                           dataStructureType=PARALLEL_VTK_POLYDATA, &
                           meshdataFormat="Float64")
  CALL obj%CLOSE()

  aline = GetLine(file2, "<PPolyData ")
  CALL OK(HasAttr(aline, "GhostLevel", [0]), &
          "WriteDataStructureTag: GhostLevel of PPolyData")
  aline = GetLine(file2, "<PPoints>")
  CALL OK(LEN_TRIM(aline) .GT. 0, &
          "WriteDataStructureTag: PPoints of PPolyData")
  aline = GetLine(file2, "<PDataArray ")
  CALL OK(INDEX(aline, ' type="Float64"') .GT. 0, &
          "WriteDataStructureTag: PDataArray type of PPolyData")
  CALL OK(HasAttr(aline, "NumberOfComponents", [3]), &
          "WriteDataStructureTag: NumberOfComponents of PPolyData")
  CALL obj%DEALLOCATE(delete=math%yes)
END BLOCK

CONTAINS

! Return the first line that contains key; blank if there is none.
FUNCTION GetLine(fname, key) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: fname
  !! file name
  CHARACTER(*), INTENT(IN) :: key
  !! text to look for
  CHARACTER(4096) :: ans
  !! the line
  CHARACTER(4096) :: aline
  CHARACTER(256) :: iomsg
  INTEGER(I4B) :: unitNo, iostat

  ans = ""
  OPEN (NEWUNIT=unitNo, FILE=fname, STATUS="OLD", ACTION="READ")
  readLoop: DO
    READ (unitNo, "(A)", IOSTAT=iostat, IOMSG=iomsg) aline
    IF (iostat .NE. 0) EXIT readLoop
    IF (INDEX(aline, key) .GT. 0) THEN
      ans = aline
      EXIT readLoop
    END IF
  END DO readLoop
  CLOSE (unitNo)
END FUNCTION GetLine

! True if the attribute is in aline and holds the numbers in vals.
! Reading the text as reals works for integer attributes too.
FUNCTION HasAttr(aline, name, vals) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: aline
  !! a line with a tag
  CHARACTER(*), INTENT(IN) :: name
  !! attribute name
  INTEGER(I4B), INTENT(IN) :: vals(:)
  !! expected values
  LOGICAL :: ans
  !! result of the check
  CHARACTER(256) :: iomsg
  INTEGER(I4B) :: i1, i2, iostat
  REAL(DFP) :: found(SIZE(vals))

  ans = .FALSE.
  i1 = INDEX(aline, " "//name//'="')
  IF (i1 .EQ. 0) RETURN
  i1 = i1 + LEN(name) + 3
  i2 = INDEX(aline(i1:), '"')
  IF (i2 .LE. 1) RETURN
  READ (aline(i1:i1 + i2 - 2), *, IOSTAT=iostat, IOMSG=iomsg) found
  IF (iostat .NE. 0) RETURN
  ans = ALL(ABS(found - REAL(vals, DFP)) .LT. 1.0E-12_DFP)
END FUNCTION HasAttr

END PROGRAM main
