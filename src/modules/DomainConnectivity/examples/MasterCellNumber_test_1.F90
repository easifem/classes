!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Master cell numbers of facet elements
!
! MasterCellNumber(ii) returns the master cell of entry ii of the
! facet to cell data. The vector form takes a list of entries. The
! form without arguments returns the master cells of all entries; it
! returns an empty array if the data is not initiated.
!
! Entry ii is the ii-th facet element, not the facet element number.
! Entry 2 is line 6 = [5, 2], whose master cell is element 15.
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

! Test 1: no data gives an empty array
BLOCK
  TYPE(DomainConnectivity_) :: empty
  CALL OK(SIZE(empty%MasterCellNumber()) .EQ. 0_I4B, "empty data")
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

! Test 2: one entry
CALL OK(obj%MasterCellNumber(2_I4B) .EQ. 15_I4B, "entry 2")

! Test 3: a list of entries
BLOCK
  INTEGER(I4B) :: cells(2)
  cells = obj%MasterCellNumber([2_I4B, 1_I4B])
  CALL OK(cells(1) .EQ. 15_I4B, "list: entry 2")
  CALL OK(cells(2) .EQ. obj%MasterCellNumber(1_I4B), "list: entry 1")
END BLOCK

! Test 4: all entries
BLOCK
  INTEGER(I4B), ALLOCATABLE :: cells(:)
  cells = obj%MasterCellNumber()
  CALL OK(SIZE(cells) .EQ. 8_I4B, "all: size")
  CALL OK(cells(2) .EQ. 15_I4B, "all: entry 2")
  CALL OK(ALL(cells .GE. 13_I4B .AND. cells .LE. 16_I4B), &
          "all: cells are 13 to 16")
END BLOCK

facetMesh => NULL()
cellMesh => NULL()
CALL obj%DEALLOCATE()
CALL dom%DEALLOCATE()
CALL meshfile%DEALLOCATE()
END PROGRAM main
