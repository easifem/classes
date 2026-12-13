!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Facet to cell data between a master and a slave domain
!
! InitiateFacetToCellData(facetMesh, masterDomain, slaveDomain) finds
! the master cell of each facet element in the cell mesh of
! masterDomain and the slave cell in the cell mesh of slaveDomain.
! The cell mesh is the mesh of dimension xidim(facetMesh) + 1.
!
! Both domains are read from the same file, so the master cell and
! the slave cell of each boundary line are the same element. Line 6
! (entry 2) lies on local facet 1 of element 15 in both domains.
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
TYPE(FEDomain_) :: masterDom, slaveDom
TYPE(DomainConnectivity_) :: obj
CLASS(AbstractMesh_), POINTER :: facetMesh

CALL e%SetQuietMode(math%yes)

CALL meshfile%Initiate(filename=filename, mode="READ")
CALL meshfile%OPEN()
CALL masterDom%Initiate(hdf5=meshfile, group="")
CALL slaveDom%Initiate(hdf5=meshfile, group="")
CALL masterDom%InitiateFacetElements()
CALL slaveDom%InitiateFacetElements()

facetMesh => masterDom%GetMeshPointer(DIM=1_I4B)

CALL obj%InitiateFacetToCellData(facetMesh=facetMesh, &
                                 masterDomain=masterDom, &
                                 slaveDomain=slaveDom)

! Test 1: one entry per facet element
CALL OK(obj%isFacetToCell, "isFacetToCell is true")
CALL OK(obj%GetTotalFacet() .EQ. 8_I4B, "eight facets")

! Test 2: line 6 in both domains
CALL OK(obj%GlobalFacetID(2_I4B) .EQ. 6_I4B, "entry 2 is line 6")
CALL OK(obj%MasterCellNumber(2_I4B) .EQ. 15_I4B, "master cell 15")
CALL OK(obj%SlaveCellNumber(2_I4B) .EQ. 15_I4B, "slave cell 15")
CALL OK(obj%MasterFacetLocalID(2_I4B) .EQ. 1_I4B, "master facet 1")
CALL OK(obj%SlaveFacetLocalID(2_I4B) .EQ. 1_I4B, "slave facet 1")

! Test 3: same mesh, so master and slave data agree for every facet
CALL OK(ALL(obj%MasterCellNumber() .EQ. obj%SlaveCellNumber()), &
        "master cells equal slave cells")
CALL OK(ALL(obj%MasterCellNumber() .GE. 13_I4B), &
        "every facet has a master cell")
CALL OK(ALL(obj%MasterFacetLocalID() .EQ. obj%SlaveFacetLocalID()), &
        "master local facets equal slave local facets")
BLOCK
  INTEGER(I4B), ALLOCATABLE :: dimtag(:, :)

  dimtag = obj%SlaveDimTag(.FALSE.)
  CALL OK(ALL(dimtag(1, :) .EQ. 2_I4B), "slave dim is 2")
  CALL OK(ALL(dimtag(2, :) .EQ. 1_I4B), "slave entity is 1")
END BLOCK

facetMesh => NULL()
CALL obj%DEALLOCATE()
CALL masterDom%DEALLOCATE()
CALL slaveDom%DEALLOCATE()
CALL meshfile%DEALLOCATE()
END PROGRAM main
