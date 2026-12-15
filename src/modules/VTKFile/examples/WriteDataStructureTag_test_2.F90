!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: The GhostLevel attribute of the parallel grids is 0
!
! The tags PRectilinearGrid, PStructuredGrid and PUnstructuredGrid have
! the attribute GhostLevel, the number of ghost layers. VTK reads it as
! an integer. VTKFile_ writes no ghost cells, so the value is 0.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE VTKFile_Class, ONLY: PARALLEL_VTK_RECTILINEARGRID
USE VTKFile_Class, ONLY: PARALLEL_VTK_STRUCTUREDGRID
USE VTKFile_Class, ONLY: PARALLEL_VTK_UNSTRUCTUREDGRID
USE VTKFile_Class, ONLY: VTK_ASCII
USE VTKFile_Class, ONLY: VTKFile_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: file1 = &
                           "./WriteDataStructureTag_test_2a.pvtr"
CHARACTER(*), PARAMETER :: file2 = &
                           "./WriteDataStructureTag_test_2b.pvts"
CHARACTER(*), PARAMETER :: file3 = &
                           "./WriteDataStructureTag_test_2c.pvtu"
TYPE(VTKFile_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: parallel rectilinear grid
BLOCK
  CALL obj%InitiateVTKFile(filename=file1, mode="NEW", &
                           dataFormat=VTK_ASCII, &
                           dataStructureType= &
                           PARALLEL_VTK_RECTILINEARGRID, &
                           WholeExtent=[0, 2, 0, 1, 0, 0], &
                           meshdataFormat="Float64")
  CALL obj%CLOSE()
  CALL CheckGhostLevel(file1, "PRectilinearGrid")
  CALL obj%DEALLOCATE(delete=math%yes)
END BLOCK

! Test 2: parallel structured grid
BLOCK
  CALL obj%InitiateVTKFile(filename=file2, mode="NEW", &
                           dataFormat=VTK_ASCII, &
                           dataStructureType= &
                           PARALLEL_VTK_STRUCTUREDGRID, &
                           WholeExtent=[0, 2, 0, 1, 0, 0], &
                           meshdataFormat="Float64")
  CALL obj%CLOSE()
  CALL CheckGhostLevel(file2, "PStructuredGrid")
  CALL obj%DEALLOCATE(delete=math%yes)
END BLOCK

! Test 3: parallel unstructured grid
BLOCK
  CALL obj%InitiateVTKFile(filename=file3, mode="NEW", &
                           dataFormat=VTK_ASCII, &
                           dataStructureType= &
                           PARALLEL_VTK_UNSTRUCTUREDGRID, &
                           meshdataFormat="Float64")
  CALL obj%CLOSE()
  CALL CheckGhostLevel(file3, "PUnstructuredGrid")
  CALL obj%DEALLOCATE(delete=math%yes)
END BLOCK

CONTAINS

! Check that the start tag has GhostLevel="0"
SUBROUTINE CheckGhostLevel(fname, tagName)
  CHARACTER(*), INTENT(IN) :: fname
  !! file name
  CHARACTER(*), INTENT(IN) :: tagName
  !! name of the data structure tag
  CHARACTER(4096) :: aline
  CHARACTER(256) :: iomsg
  INTEGER(I4B) :: unitNo, iostat
  LOGICAL :: isFound

  isFound = .FALSE.
  OPEN (NEWUNIT=unitNo, FILE=fname, STATUS="OLD", ACTION="READ")
  readLoop: DO
    READ (unitNo, "(A)", IOSTAT=iostat, IOMSG=iomsg) aline
    IF (iostat .NE. 0) EXIT readLoop
    isFound = INDEX(aline, "<"//tagName//" ") .GT. 0
    IF (isFound) EXIT readLoop
  END DO readLoop
  CLOSE (unitNo)

  CALL OK(isFound, "WriteDataStructureTag: <"//tagName//">")
  CALL OK(isFound .AND. INDEX(aline, ' GhostLevel="0"') .GT. 0, &
          "WriteDataStructureTag: GhostLevel of "//tagName)
END SUBROUTINE CheckGhostLevel

END PROGRAM main
