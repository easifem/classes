!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Slave cell numbers of facet elements
!
! SlaveCellNumber(ii) returns the slave cell of entry ii of the facet
! to cell data, or 0 if the facet has no slave cell. The vector form
! takes a list of entries. The form without arguments returns the
! slave cells of all entries; it returns an empty array if the data
! is not initiated.
!
! The data is made from a master and a slave domain read from the
! same file, so the slave cell equals the master cell. Entry 2 is
! line 6 = [5, 2], whose slave cell is element 15.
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

! Test 1: no data gives an empty array
BLOCK
  TYPE(DomainConnectivity_) :: empty
  CALL OK(SIZE(empty%SlaveCellNumber()) .EQ. 0_I4B, "empty data")
END BLOCK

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

! Test 2: one entry
CALL OK(obj%SlaveCellNumber(2_I4B) .EQ. 15_I4B, "entry 2")

! Test 3: a list of entries
BLOCK
  INTEGER(I4B) :: cells(2)
  cells = obj%SlaveCellNumber([2_I4B, 1_I4B])
  CALL OK(cells(1) .EQ. 15_I4B, "list: entry 2")
  CALL OK(cells(2) .EQ. obj%SlaveCellNumber(1_I4B), "list: entry 1")
END BLOCK

! Test 4: all entries equal the master cells
BLOCK
  INTEGER(I4B), ALLOCATABLE :: cells(:)
  cells = obj%SlaveCellNumber()
  CALL OK(SIZE(cells) .EQ. 8_I4B, "all: size")
  CALL OK(ALL(cells .EQ. obj%MasterCellNumber()), "all: master cells")
END BLOCK

facetMesh => NULL()
CALL obj%DEALLOCATE()
CALL masterDom%DEALLOCATE()
CALL slaveDom%DEALLOCATE()
CALL meshfile%DEALLOCATE()
END PROGRAM main
