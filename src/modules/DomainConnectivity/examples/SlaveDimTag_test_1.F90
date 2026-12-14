!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Dimension and entity of the slave cells of facet elements
!
! SlaveDimTag(ii) returns [dim, entityNum] of the slave cell of entry
! ii of the facet to cell data, or [0, 0] if the facet has no slave
! cell. The vector form returns one column per entry.
! SlaveDimTag(isTranspose) returns the values of all entries: shape
! (2, n), or (n, 2) if isTranspose is true.
!
! On the two-region mesh only line 16 has a slave cell: element 19
! (entity 1) or element 20 (entity 2). The other lines give [0, 0].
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
INTEGER(I4B) :: ii, iface, ntotal, entity

CALL e%SetQuietMode(math%yes)

! Test 1: no data gives an empty array
BLOCK
  TYPE(DomainConnectivity_) :: empty
  CALL OK(SIZE(empty%SlaveDimTag(.TRUE.)) .EQ. 0_I4B, "empty data")
END BLOCK

CALL meshfile%Initiate(filename=filename, mode="READ")
CALL meshfile%OPEN()
CALL dom%Initiate(hdf5=meshfile, group="")
CALL dom%InitiateFacetElements()
facetMesh => dom%GetMeshPointer(DIM=1_I4B)
CALL obj%InitiateFacetToCellData(facetMesh=facetMesh, cellDomain=dom)

ntotal = obj%GetTotalFacet()
iface = 0
DO ii = 1, ntotal
  IF (obj%GlobalFacetID(ii) .EQ. 16_I4B) iface = ii
END DO
entity = MERGE(1, 2, obj%SlaveCellNumber(iface) .EQ. 19)

! Test 2: one entry
CALL OK(ALL(obj%SlaveDimTag(iface) .EQ. [2, entity]), "line 16")

! Test 3: a list of entries, one column per entry
BLOCK
  INTEGER(I4B) :: dimtag(2, 1)
  dimtag = obj%SlaveDimTag([iface])
  CALL OK(ALL(dimtag(:, 1) .EQ. [2, entity]), "list: line 16")
END BLOCK

! Test 4: all entries, shape (2, n); only one entry is not zero
BLOCK
  INTEGER(I4B), ALLOCATABLE :: dimtag(:, :)
  dimtag = obj%SlaveDimTag(.FALSE.)
  CALL OK(ALL(SHAPE(dimtag) .EQ. [2, ntotal]), "all: shape (2, n)")
  CALL OK(COUNT(dimtag(1, :) .NE. 0_I4B) .EQ. 1_I4B, &
          "all: one slave cell")
END BLOCK

! Test 5: all entries, transposed, shape (n, 2)
BLOCK
  INTEGER(I4B), ALLOCATABLE :: dimtag(:, :)
  dimtag = obj%SlaveDimTag(.TRUE.)
  CALL OK(ALL(SHAPE(dimtag) .EQ. [ntotal, 2]), "transpose: shape (n, 2)")
  CALL OK(ALL(dimtag(iface, :) .EQ. [2, entity]), "transpose: line 16")
END BLOCK

facetMesh => NULL()
CALL obj%DEALLOCATE()
CALL dom%DEALLOCATE()
CALL meshfile%DEALLOCATE()
END PROGRAM main
