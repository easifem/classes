!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Facet to cell data of a boundary mesh and its cell mesh
!
! InitiateFacetToCellData(facetMesh, cellMesh, dim, isMaster) finds,
! for each facet element, the cell of cellMesh that contains it and
! the local facet number of the facet in that cell. With
! isMaster=.TRUE. the cell is stored as the master cell.
!
! The facet elements are the eight boundary lines (5 to 12). Entry ii
! of the data belongs to the ii-th facet element, so entry 2 is line
! 6 = [5, 2]. Its master cell is element 15 = [5, 2, 8, 9], and the
! line is local facet 1 of that cell. No line has a slave cell.
!
! The cell mesh needs its facet elements, so the test calls
! InitiateFacetElements of the domain first.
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
USE GlobalData, ONLY: LGT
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

CALL meshfile%Initiate(filename=filename, mode="READ")
CALL meshfile%OPEN()
CALL dom%Initiate(hdf5=meshfile, group="")
CALL dom%InitiateFacetElements()

facetMesh => dom%GetMeshPointer(DIM=1_I4B)
cellMesh => dom%GetMeshPointer(DIM=2_I4B)

CALL obj%InitiateFacetToCellData(facetMesh=facetMesh, &
                                 cellMesh=cellMesh, &
                                 DIM=2_I4B, isMaster=.TRUE.)

! Test 1: one entry per facet element
CALL OK(obj%isFacetToCell, "isFacetToCell is true")
CALL OK(obj%GetTotalFacet() .EQ. 8_I4B, "eight facets")

! Test 2: line 6 lies on facet 1 of element 15
CALL OK(obj%GlobalFacetID(2_I4B) .EQ. 6_I4B, "entry 2 is line 6")
CALL OK(obj%MasterCellNumber(2_I4B) .EQ. 15_I4B, "master cell 15")
CALL OK(obj%MasterFacetLocalID(2_I4B) .EQ. 1_I4B, "local facet 1")
CALL OK(ALL(obj%MasterDimTag(2_I4B) .EQ. [2, 1]), "master dim, entity")

! Test 3: every facet matches a local facet of its master cell
BLOCK
  INTEGER(I4B) :: ii
  LOGICAL(LGT) :: isok

  isok = .TRUE.
  DO ii = 1, obj%GetTotalFacet()
    isok = isok .AND. IsFacetOfCell(cellMesh, facetMesh, &
                                    obj%GlobalFacetID(ii), &
                                    obj%MasterCellNumber(ii), &
                                    obj%MasterFacetLocalID(ii))
  END DO
  CALL OK(isok, "facet nodes equal the local facet nodes of the cell")
END BLOCK

! Test 4: boundary facets have no slave cell
CALL OK(ALL(obj%SlaveCellNumber() .EQ. 0_I4B), "no slave cell")

facetMesh => NULL()
cellMesh => NULL()
CALL obj%DEALLOCATE()
CALL dom%DEALLOCATE()
CALL meshfile%DEALLOCATE()

CONTAINS

! True if the nodes of facet element facetID are the nodes of local
! facet localFacetID of cell element cellID.
FUNCTION IsFacetOfCell(cmesh, fmesh, facetID, cellID, &
                       localFacetID) RESULT(ans)
  CLASS(AbstractMesh_), INTENT(IN) :: cmesh
  CLASS(AbstractMesh_), INTENT(IN) :: fmesh
  INTEGER(I4B), INTENT(IN) :: facetID
  INTEGER(I4B), INTENT(IN) :: cellID
  INTEGER(I4B), INTENT(IN) :: localFacetID
  LOGICAL(LGT) :: ans

  INTEGER(I4B), ALLOCATABLE :: con(:), fcon(:)
  INTEGER(I4B) :: jj

  ans = .FALSE.
  IF (cellID .LE. 0 .OR. localFacetID .LE. 0) RETURN
  con = fmesh%GetConnectivity(globalElement=facetID)
  fcon = cmesh%GetFacetConnectivity(globalElement=cellID, &
                                    iface=localFacetID)
  IF (SIZE(con) .NE. SIZE(fcon)) RETURN
  DO jj = 1, SIZE(con)
    IF (.NOT. ANY(fcon .EQ. con(jj))) RETURN
  END DO
  ans = .TRUE.
END FUNCTION IsFacetOfCell

END PROGRAM main
