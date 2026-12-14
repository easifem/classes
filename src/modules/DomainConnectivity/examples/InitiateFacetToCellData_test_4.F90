!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Facet to cell data of an internal boundary in a domain
!
! InitiateFacetToCellData(facetMesh, cellDomain) works like the
! cellMesh version, but takes the cell mesh from cellDomain: the
! mesh of dimension xidim(facetMesh) + 1. A boundary facet has one
! cell, an internal facet has two.
!
! Line 16 = [2, 5] is the interface x = 1 between elements 19 and 20.
! Element 19 is in surface entity 1, element 20 in entity 2.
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
USE HDF5File_Class, ONLY: HDF5File_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = &
  "./meshdata/very_small_quad4_mesh_two_region.h5"
TYPE(HDF5File_) :: meshfile
TYPE(FEDomain_) :: dom
TYPE(DomainConnectivity_) :: obj
CLASS(AbstractMesh_), POINTER :: facetMesh
INTEGER(I4B) :: ii, iface, nslave

CALL e%SetQuietMode(math%yes)

CALL meshfile%Initiate(filename=filename, mode="READ")
CALL meshfile%OPEN()
CALL dom%Initiate(hdf5=meshfile, group="")
CALL dom%InitiateFacetElements()

facetMesh => dom%GetMeshPointer(DIM=1_I4B)

CALL obj%InitiateFacetToCellData(facetMesh=facetMesh, cellDomain=dom)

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
  CALL OK(ALL(obj%MasterDimTag(iface) .EQ. &
              [2, MERGE(1, 2, master .EQ. 19)]), &
          "master dim and entity")
  CALL OK(ALL(obj%SlaveDimTag(iface) .EQ. &
              [2, MERGE(1, 2, slave .EQ. 19)]), &
          "slave dim and entity")
END BLOCK

! Test 3: only line 16 has a slave cell; every line has a master cell
nslave = COUNT(obj%SlaveCellNumber() .NE. 0_I4B)
CALL OK(nslave .EQ. 1_I4B, "one internal facet")
CALL OK(ALL(obj%MasterCellNumber() .GE. 18_I4B), &
        "every line has a master cell")

facetMesh => NULL()
CALL obj%DEALLOCATE()
CALL dom%DEALLOCATE()
CALL meshfile%DEALLOCATE()
END PROGRAM main
