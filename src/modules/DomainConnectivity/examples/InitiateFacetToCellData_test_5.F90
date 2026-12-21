!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Facet to cell data: repeated calls, two sides, order 2, points
!
! The test does not call InitiateFacetElements of the domains: the search
! for the local facet must not need the facet elements of the cell mesh.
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
!
! The mesh very_small_quad9_mesh.msh.txt has Quadrangle9 and Line3
! elements on the same square. Its cells 13, 14, 15, 16 are the cells
! 16, 14, 13, 15 of the first mesh. The lines have the same numbers.

PROGRAM main
USE AbstractMesh_Class, ONLY: AbstractMesh_
USE BaseType, ONLY: math => TypeMathOpt
USE DomainConnectivity_Class, ONLY: DomainConnectivity_
USE ExceptionHandler_Class, ONLY: e
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: I4B
USE HDF5File_Class, ONLY: HDF5File_
USE MSHFile_Class, ONLY: MSHFile_
USE Test_Method, ONLY: OK
IMPLICIT NONE

! cells of the lines 5 to 12
INTEGER(I4B), PARAMETER :: quad4cells(8) = [13, 15, 14, 16, 13, 14, 15, 16]
INTEGER(I4B), PARAMETER :: quad9cells(8) = [15, 16, 14, 13, 15, 14, 16, 13]
TYPE(FEDomain_) :: dom1, dom2, dom9
CLASS(AbstractMesh_), POINTER :: facetMesh, cellMesh1, cellMesh2

CALL e%SetQuietMode(math%yes)

CALL ReadMesh("very_small_quad4_mesh", dom1)
CALL ReadMesh("very_small_quad4_mesh", dom2)
CALL ReadQuad9(dom9)

facetMesh => dom1%GetMeshPointer(DIM=1_I4B)
cellMesh1 => dom1%GetMeshPointer(DIM=2_I4B)
cellMesh2 => dom2%GetMeshPointer(DIM=2_I4B)

! Test 1: facets and a cell mesh, the second call does nothing
BLOCK
  TYPE(DomainConnectivity_) :: obj

  CALL obj%InitiateFacetToCellData(facetMesh=facetMesh, &
                                   cellMesh=cellMesh1, DIM=2_I4B)
  CALL OK(obj%isFacetToCell, "mesh: isFacetToCell is true")
  CALL obj%InitiateFacetToCellData(facetMesh=facetMesh, &
                                   cellMesh=cellMesh1, DIM=2_I4B)
  CALL OK(obj%GetTotalFacet() .EQ. 8_I4B, "mesh: second call")
  CALL OK(ALL(obj%MasterCellNumber() .EQ. quad4cells), "mesh: cells")
END BLOCK

! Test 2: facets and a domain, the second call does nothing
BLOCK
  TYPE(DomainConnectivity_) :: obj

  CALL obj%InitiateFacetToCellData(facetMesh=facetMesh, cellDomain=dom1)
  CALL OK(obj%isFacetToCell, "domain: isFacetToCell is true")
  CALL obj%InitiateFacetToCellData(facetMesh=facetMesh, cellDomain=dom1)
  CALL OK(obj%GetTotalFacet() .EQ. 8_I4B, "domain: second call")
  CALL OK(ALL(obj%MasterCellNumber() .EQ. quad4cells), "domain: cells")
END BLOCK

! Test 3: one call for the master cells and one for the slave cells give
! the same data as one call with both domains
BLOCK
  TYPE(DomainConnectivity_) :: obj, both

  CALL obj%InitiateFacetToCellData(facetMesh=facetMesh, &
                                   cellMesh=cellMesh1, DIM=2_I4B, &
                                   isMaster=.TRUE.)
  CALL OK(ALL(obj%SlaveCellNumber() .EQ. 0), "no slave cells yet")
  CALL obj%InitiateFacetToCellData(facetMesh=facetMesh, &
                                   cellMesh=cellMesh2, DIM=2_I4B, &
                                   isMaster=.FALSE.)
  CALL both%InitiateFacetToCellData(facetMesh=facetMesh, &
                                    masterDomain=dom1, slaveDomain=dom2)

  CALL OK(ALL(obj%MasterCellNumber() .EQ. quad4cells), &
          "master cells are kept")
  CALL OK(ALL(obj%SlaveCellNumber() .EQ. quad4cells), "slave cells")
  CALL OK(ALL(obj%SlaveCellNumber() .EQ. both%SlaveCellNumber()), &
          "slave cells as from two domains")
  CALL OK(ALL(obj%SlaveFacetLocalID() .EQ. both%SlaveFacetLocalID()), &
          "slave local facets as from two domains")
  CALL OK(ALL(obj%GlobalFacetID() .EQ. both%GlobalFacetID()), &
          "facet numbers as from two domains")
END BLOCK

! Test 4: facets and cells of order 2
BLOCK
  TYPE(DomainConnectivity_) :: obj
  CLASS(AbstractMesh_), POINTER :: fmesh, cmesh
  INTEGER(I4B), ALLOCATABLE :: con(:), fcon(:)
  INTEGER(I4B) :: ii, jj

  CALL obj%InitiateFacetToCellData( &
    facetMesh=dom9%GetMeshPointer(DIM=1_I4B), cellDomain=dom9)
  CALL OK(ALL(obj%MasterCellNumber() .EQ. quad9cells), "order 2: cells")
  CALL OK(ALL(obj%SlaveCellNumber() .EQ. 0), "order 2: no slave cells")

  fmesh => dom9%GetMeshPointer(DIM=1_I4B)
  cmesh => dom9%GetMeshPointer(DIM=2_I4B)
  DO ii = 1, obj%GetTotalFacet()
    con = fmesh%GetConnectivity(globalElement=obj%GlobalFacetID(ii))
    fcon = cmesh%GetFacetConnectivity( &
           globalElement=obj%MasterCellNumber(ii), &
           iface=obj%MasterFacetLocalID(ii))
    CALL OK(ALL([(ANY(fcon .EQ. con(jj)), jj=1, SIZE(con))]), &
            "order 2: local facet")
  END DO
END BLOCK

! Test 5: point facets and line cells, two lines meet at each corner
BLOCK
  TYPE(DomainConnectivity_) :: obj

  CALL obj%InitiateFacetToCellData( &
    facetMesh=dom1%GetMeshPointer(DIM=0_I4B), cellDomain=dom1)
  CALL OK(ALL(obj%GlobalFacetID() .EQ. [1, 2, 3, 4]), "points: facets")
  CALL OK(ALL(obj%MasterCellNumber() .EQ. [5, 6, 7, 8]), "points: master")
  CALL OK(ALL(obj%SlaveCellNumber() .EQ. [9, 11, 10, 12]), "points: slave")
  CALL OK(ALL(obj%MasterFacetLocalID() .EQ. [1, 2, 1, 2]), &
          "points: master local facet")
  CALL OK(ALL(obj%SlaveFacetLocalID() .EQ. [1, 1, 2, 2]), &
          "points: slave local facet")
END BLOCK

NULLIFY (facetMesh, cellMesh1, cellMesh2)
CALL dom1%DEALLOCATE()
CALL dom2%DEALLOCATE()
CALL dom9%DEALLOCATE()

CONTAINS

!----------------------------------------------------------------------------
!                                                                   ReadQuad9
!----------------------------------------------------------------------------

! Read the mesh of order 2 through an HDF5 file.

SUBROUTINE ReadQuad9(obj)
  TYPE(FEDomain_), INTENT(INOUT) :: obj
  !! domain

  CHARACTER(*), PARAMETER :: h5Name = &
    "InitiateFacetToCellData_test_5_quad9.h5"
  TYPE(MSHFile_) :: source
  TYPE(HDF5File_) :: meshfile
  INTEGER :: unitno

  CALL source%Initiate( &
    filename="./meshdata/very_small_quad9_mesh.msh.txt", STATUS="OLD", &
    ACTION="READ")
  CALL source%OPEN()
  CALL source%READ()
  CALL meshfile%Initiate(filename=h5Name, mode="NEW")
  CALL meshfile%SetOverwriteStat(math%yes)
  CALL meshfile%OPEN()
  CALL source%Export(hdf5=meshfile, group="")
  CALL source%DEALLOCATE()
  CALL obj%Initiate(hdf5=meshfile, group="")
  CALL meshfile%DEALLOCATE()

  OPEN (NEWUNIT=unitno, FILE=h5Name, STATUS="OLD", ACTION="READWRITE")
  CLOSE (unitno, STATUS="DELETE")
END SUBROUTINE ReadQuad9

!----------------------------------------------------------------------------
!                                                                    ReadMesh
!----------------------------------------------------------------------------

! Read a domain from an HDF5 file of meshdata.

SUBROUTINE ReadMesh(name, obj)
  CHARACTER(*), INTENT(IN) :: name
  !! name of the mesh, without extension
  TYPE(FEDomain_), INTENT(INOUT) :: obj
  !! domain

  TYPE(HDF5File_) :: meshfile

  CALL meshfile%Initiate(filename="./meshdata/"//name//".h5", mode="READ")
  CALL meshfile%OPEN()
  CALL obj%Initiate(hdf5=meshfile, group="")
  CALL meshfile%DEALLOCATE()
END SUBROUTINE ReadMesh

END PROGRAM main
