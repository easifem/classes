!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Display the facet to cell data
!
! DisplayFacetToCellData writes msg, a header line, and one line per
! entry: the facet element number, then [cell, local facet, dim,
! entity] of the master cell and of the slave cell. It writes nothing
! if the data is not initiated.
!
! The test writes to a scratch file and counts its non-blank lines:
! the message, the header and eight entries give 10 lines.
!
! The mesh very_small_quad4_mesh.h5 is the unit square: four
! Quadrangle4 elements (13 to 16), eight Line2 elements (5 to 12) on
! the boundary curves, four Point elements (1 to 4), and nine nodes:
!
!   3 ---- 6 ---- 4
!   |  14  |  16  |
!   7 ---- 9 ---- 8
!   |  13  |  15  |
!   1 ---- 5 ---- 2

PROGRAM main
USE AbstractMesh_Class, ONLY: AbstractMesh_
USE BaseType, ONLY: math => TypeMathOpt
USE DomainConnectivity_Class, ONLY: DomainConnectivity_
USE ExceptionHandler_Class, ONLY: e
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: I4B
USE HDF5File_Class, ONLY: HDF5File_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = &
  "./meshdata/very_small_quad4_mesh.h5"
TYPE(HDF5File_) :: meshfile
TYPE(FEDomain_) :: dom
TYPE(DomainConnectivity_) :: obj
CLASS(AbstractMesh_), POINTER :: facetMesh, cellMesh

CALL e%SetQuietMode(math%yes)

! Test 1: no data writes nothing
BLOCK
  INTEGER(I4B) :: unitno
  OPEN (newunit=unitno, status="SCRATCH", action="READWRITE")
  CALL obj%DisplayFacetToCellData(msg="facetToCell", unitno=unitno)
  CALL OK(CountLines(unitno) .EQ. 0_I4B, "no data: no lines")
  CLOSE (unitno)
END BLOCK

CALL meshfile%Initiate(filename=filename, mode="READ")
CALL meshfile%OPEN()
CALL dom%Initiate(hdf5=meshfile, group="")
CALL dom%InitiateFacetElements()
facetMesh => dom%GetMeshPointer(DIM=1_I4B)
cellMesh => dom%GetMeshPointer(DIM=2_I4B)
CALL obj%InitiateFacetToCellData(facetMesh=facetMesh, &
                                 cellMesh=cellMesh, &
                                 DIM=2_I4B, isMaster=.TRUE.)

! Test 2: message, header and one line per entry
BLOCK
  INTEGER(I4B) :: unitno
  OPEN (newunit=unitno, status="SCRATCH", action="READWRITE")
  CALL obj%DisplayFacetToCellData(msg="facetToCell", unitno=unitno)
  CALL OK(CountLines(unitno) .EQ. 10_I4B, "10 lines")
  CLOSE (unitno)
END BLOCK

! Display on screen
CALL obj%DisplayFacetToCellData(msg="facetToCell")

facetMesh => NULL()
cellMesh => NULL()
CALL obj%DEALLOCATE()
CALL dom%DEALLOCATE()
CALL meshfile%DEALLOCATE()

CONTAINS

! Number of non-blank lines written to unitno
FUNCTION CountLines(unitno) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: unitno
  INTEGER(I4B) :: ans

  CHARACTER(256) :: line, iomsg
  INTEGER(I4B) :: ios

  REWIND (unitno)
  ans = 0
  readloop: DO
    READ (unitno, "(A)", iostat=ios, iomsg=iomsg) line
    IF (ios .NE. 0) EXIT readloop
    IF (LEN_TRIM(line) .GT. 0) ans = ans + 1
  END DO readloop
END FUNCTION CountLines

END PROGRAM main
