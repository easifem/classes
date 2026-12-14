!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Facet element numbers of the entries of facet to cell data
!
! GlobalFacetID(ii) returns the global element number of the facet
! element of entry ii. The vector form takes a list of entries. The
! form without arguments returns the numbers of all entries; it
! returns an empty array if the data is not initiated.
!
! The entries follow the facet element numbers in increasing order,
! so the eight boundary lines 5 to 12 give entries 1 to 8.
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
INTEGER(I4B) :: ii

CALL e%SetQuietMode(math%yes)

! Test 1: no data gives an empty array
BLOCK
  TYPE(DomainConnectivity_) :: empty
  CALL OK(SIZE(empty%GlobalFacetID()) .EQ. 0_I4B, "empty data")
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
CALL OK(obj%GlobalFacetID(1_I4B) .EQ. 5_I4B, "entry 1 is line 5")
CALL OK(obj%GlobalFacetID(8_I4B) .EQ. 12_I4B, "entry 8 is line 12")

! Test 3: a list of entries
CALL OK(ALL(obj%GlobalFacetID([3_I4B, 2_I4B]) .EQ. [7, 6]), &
        "list: entries 3 and 2")

! Test 4: all entries
CALL OK(ALL(obj%GlobalFacetID() .EQ. [(ii, ii=5, 12)]), &
        "all: lines 5 to 12")

facetMesh => NULL()
cellMesh => NULL()
CALL obj%DEALLOCATE()
CALL dom%DEALLOCATE()
CALL meshfile%DEALLOCATE()
END PROGRAM main
