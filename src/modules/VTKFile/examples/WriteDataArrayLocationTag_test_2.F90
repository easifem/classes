!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: PPointData and PCellData of parallel image data and poly data
!
! WriteDataArrayLocationTag adds the prefix "P" to the element name for
! all parallel data structures. This test checks parallel image data
! and parallel poly data.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
USE VTKFile_Class, ONLY: PARALLEL_VTK_IMAGEDATA
USE VTKFile_Class, ONLY: PARALLEL_VTK_POLYDATA
USE VTKFile_Class, ONLY: VTK_ASCII
USE VTKFile_Class, ONLY: VTKFile_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: file1 = &
                           "./WriteDataArrayLocationTag_test_2a.pvti"
CHARACTER(*), PARAMETER :: file2 = &
                           "./WriteDataArrayLocationTag_test_2b.pvtp"
TYPE(VTKFile_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: parallel image data
BLOCK
  CALL obj%InitiateVTKFile(filename=file1, mode="NEW", &
                           dataFormat=VTK_ASCII, &
                           dataStructureType=PARALLEL_VTK_IMAGEDATA, &
                           WholeExtent=[0, 1, 0, 1, 0, 1])
  CALL WriteTags()
  CALL CheckTags(file1, "PImageData")
  CALL obj%DEALLOCATE(delete=math%yes)
END BLOCK

! Test 2: parallel poly data
BLOCK
  CALL obj%InitiateVTKFile(filename=file2, mode="NEW", &
                           dataFormat=VTK_ASCII, &
                           dataStructureType=PARALLEL_VTK_POLYDATA, &
                           meshdataFormat="Float64")
  CALL WriteTags()
  CALL CheckTags(file2, "PPolyData")
  CALL obj%DEALLOCATE(delete=math%yes)
END BLOCK

CONTAINS

! Write empty elements for the node data and the cell data
SUBROUTINE WriteTags()
  CALL obj%WriteDataArrayLocationTag(location=String("NODE"), &
                                     action=String("OPEN"))
  CALL obj%WriteDataArrayLocationTag(location=String("NODE"), &
                                     action=String("CLOSE"))
  CALL obj%WriteDataArrayLocationTag(location=String("CELL"), &
                                     action=String("OPEN"))
  CALL obj%WriteDataArrayLocationTag(location=String("CELL"), &
                                     action=String("CLOSE"))
  CALL obj%CLOSE()
END SUBROUTINE WriteTags

! Check the start and end tags of both elements
SUBROUTINE CheckTags(fname, msg)
  CHARACTER(*), INTENT(IN) :: fname
  !! file name
  CHARACTER(*), INTENT(IN) :: msg
  !! label of the checks

  CALL OK(HasText(fname, "<PPointData>") .AND. &
          HasText(fname, "</PPointData>"), &
          "WriteDataArrayLocationTag: PPointData of "//msg)
  CALL OK(HasText(fname, "<PCellData>") .AND. &
          HasText(fname, "</PCellData>"), &
          "WriteDataArrayLocationTag: PCellData of "//msg)
END SUBROUTINE CheckTags

! True if a line of the file contains key
FUNCTION HasText(fname, key) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: fname
  !! file name
  CHARACTER(*), INTENT(IN) :: key
  !! text to look for
  LOGICAL :: ans
  !! result of the search
  CHARACTER(4096) :: aline
  CHARACTER(256) :: iomsg
  INTEGER(I4B) :: unitNo, iostat

  ans = .FALSE.
  OPEN (NEWUNIT=unitNo, FILE=fname, STATUS="OLD", ACTION="READ")
  readLoop: DO
    READ (unitNo, "(A)", IOSTAT=iostat, IOMSG=iomsg) aline
    IF (iostat .NE. 0) EXIT readLoop
    ans = INDEX(aline, key) .GT. 0
    IF (ans) EXIT readLoop
  END DO readLoop
  CLOSE (unitNo)
END FUNCTION HasText

END PROGRAM main
