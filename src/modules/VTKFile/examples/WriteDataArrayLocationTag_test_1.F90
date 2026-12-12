!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Open and close PointData and CellData elements
!
! WriteDataArrayLocationTag writes the start (action "OPEN") or end
! (action "CLOSE") tag of the element that holds point data
! (location "NODE") or cell data (location "CELL"). Both arguments
! are case-insensitive. The generic WriteDataArray with location
! and action calls the same routine. For parallel data structures
! the element names get the prefix "P".

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
USE VTKFile_Class, ONLY: VTKFile_
USE VTKFile_Class, ONLY: PARALLEL_VTK_UNSTRUCTUREDGRID
USE VTKFile_Class, ONLY: VTK_ASCII
USE VTKFile_Class, ONLY: VTK_UNSTRUCTUREDGRID
IMPLICIT NONE

CHARACTER(*), PARAMETER :: file1 = &
                           "./WriteDataArrayLocationTag_test_1a.vtu"
CHARACTER(*), PARAMETER :: file2 = &
                           "./WriteDataArrayLocationTag_test_1b.pvtu"
TYPE(VTKFile_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: NODE gives PointData and CELL gives CellData
BLOCK
  INTEGER(I4B) :: n1, n2, n3, n4

  CALL obj%InitiateVTKFile(filename=file1, mode="NEW", &
                           dataFormat=VTK_ASCII, &
                           dataStructureType=VTK_UNSTRUCTUREDGRID)
  CALL obj%WriteDataArrayLocationTag(location=String("NODE"), &
                                     action=String("OPEN"))
  CALL obj%WriteDataArrayLocationTag(location=String("NODE"), &
                                     action=String("CLOSE"))
  ! lower case and the generic WriteDataArray
  CALL obj%WriteDataArray(location=String("cell"), &
                          action=String("open"))
  CALL obj%WriteDataArray(location=String("cell"), &
                          action=String("close"))
  CALL obj%CLOSE()

  n1 = FindLine(file1, '<PointData>')
  n2 = FindLine(file1, '</PointData>')
  n3 = FindLine(file1, '<CellData>')
  n4 = FindLine(file1, '</CellData>')
  CALL OK(n1 .GT. 0 .AND. n2 .GT. n1, &
          "WriteDataArrayLocationTag: PointData")
  CALL OK(n3 .GT. n2 .AND. n4 .GT. n3, &
          "WriteDataArrayLocationTag: CellData (generic, lower case)")
  CALL obj%DEALLOCATE(delete=math%yes)
END BLOCK

! Test 2: a parallel unstructured grid gives PPointData
BLOCK
  INTEGER(I4B) :: n1, n2

  CALL obj%InitiateVTKFile(filename=file2, mode="NEW", &
                           dataFormat=VTK_ASCII, &
                           dataStructureType= &
                           PARALLEL_VTK_UNSTRUCTUREDGRID, &
                           meshdataFormat="Float64")
  CALL obj%WriteDataArrayLocationTag(location=String("NODE"), &
                                     action=String("OPEN"))
  CALL obj%WriteDataArrayLocationTag(location=String("NODE"), &
                                     action=String("CLOSE"))
  CALL obj%CLOSE()

  n1 = FindLine(file2, '<PPointData>')
  n2 = FindLine(file2, '</PPointData>')
  CALL OK(n1 .GT. 0 .AND. n2 .GT. n1, &
          "WriteDataArrayLocationTag: PPointData")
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

END PROGRAM main
