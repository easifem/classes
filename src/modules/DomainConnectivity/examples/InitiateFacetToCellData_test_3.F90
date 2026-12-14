!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Facet to cell data of an internal boundary in a cell mesh
!
! InitiateFacetToCellData(facetMesh, cellMesh, dim) finds all cells
! of cellMesh that contain a facet element. The first cell found is
! the master cell, the second one the slave cell. A boundary facet
! has one cell, an internal facet has two.
!
! The line mesh holds the boundary lines and line 16, the interface
! x = 1. Line 16 = [2, 5] lies between elements 19 and 20; every other
! line has only a master cell.
!
! The mesh very_small_quad4_mesh_two_region.h5 is [0, 2] x [0, 1] with
! two surface entities: entity 1 has elements 18 and 19, entity 2 has
! elements 20 and 21. Line element 16 [2, 5] is the interface.
!
!   4 ---- 9 ---- 5 ---- 10 ---- 6
!   |  18  |  19  |  20  |  21   |
!   1 ---- 7 ---- 2 ---- 8 ----- 3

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
  "./meshdata/very_small_quad4_mesh_two_region.h5"
TYPE(HDF5File_) :: meshfile
TYPE(FEDomain_) :: dom
TYPE(DomainConnectivity_) :: obj
CLASS(AbstractMesh_), POINTER :: facetMesh, cellMesh
INTEGER(I4B) :: ii, iface

CALL e%SetQuietMode(math%yes)

CALL meshfile%Initiate(filename=filename, mode="READ")
CALL meshfile%OPEN()
CALL dom%Initiate(hdf5=meshfile, group="")
CALL dom%InitiateFacetElements()

facetMesh => dom%GetMeshPointer(DIM=1_I4B)
cellMesh => dom%GetMeshPointer(DIM=2_I4B)

CALL obj%InitiateFacetToCellData(facetMesh=facetMesh, &
                                 cellMesh=cellMesh, DIM=2_I4B)

! Test 1: one entry per line element
CALL OK(obj%GetTotalFacet() .EQ. facetMesh%GetTotalElements(), &
        "one entry per line")

! find the entry of line 16
iface = 0
DO ii = 1, obj%GetTotalFacet()
  IF (obj%GlobalFacetID(ii) .EQ. 16_I4B) iface = ii
END DO
CALL OK(iface .GT. 0_I4B, "line 16 has an entry")

! Test 2: line 16 lies between elements 19 and 20
BLOCK
  INTEGER(I4B) :: master, slave

  master = obj%MasterCellNumber(iface)
  slave = obj%SlaveCellNumber(iface)
  CALL OK((master .EQ. 19 .AND. slave .EQ. 20) .OR. &
          (master .EQ. 20 .AND. slave .EQ. 19), &
          "cells of line 16 are 19 and 20")
  CALL OK(IsFacetOfCell(cellMesh, facetMesh, 16_I4B, master, &
                        obj%MasterFacetLocalID(iface)), &
          "local facet in master cell")
  CALL OK(IsFacetOfCell(cellMesh, facetMesh, 16_I4B, slave, &
                        obj%SlaveFacetLocalID(iface)), &
          "local facet in slave cell")
  ! element 19 is in surface entity 1, element 20 in entity 2
  CALL OK(ALL(obj%MasterDimTag(iface) .EQ. &
              [2, MERGE(1, 2, master .EQ. 19)]), &
          "master dim and entity")
  CALL OK(ALL(obj%SlaveDimTag(iface) .EQ. &
              [2, MERGE(1, 2, slave .EQ. 19)]), &
          "slave dim and entity")
END BLOCK

! Test 3: the boundary lines have a master cell and no slave cell
BLOCK
  LOGICAL(LGT) :: isok

  isok = .TRUE.
  facetloop: DO ii = 1, obj%GetTotalFacet()
    IF (ii .EQ. iface) CYCLE facetloop
    isok = isok .AND. obj%SlaveCellNumber(ii) .EQ. 0_I4B
    isok = isok .AND. IsFacetOfCell(cellMesh, facetMesh, &
                                    obj%GlobalFacetID(ii), &
                                    obj%MasterCellNumber(ii), &
                                    obj%MasterFacetLocalID(ii))
  END DO facetloop
  CALL OK(isok, "boundary lines: one cell")
END BLOCK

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
