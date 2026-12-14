!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Dimension and entity of the master cells of facet elements
!
! MasterDimTag(ii) returns [dim, entityNum] of the master cell of
! entry ii of the facet to cell data. The vector form returns one
! column per entry. MasterDimTag(isTranspose) returns the values of
! all entries: shape (2, n), or (n, 2) if isTranspose is true. It
! returns a (0, 0) array if the data is not initiated.
!
! All cells of the unit square are in surface entity 1, so every
! master cell has dim 2 and entity 1.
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
  CALL OK(SIZE(empty%MasterDimTag(.FALSE.)) .EQ. 0_I4B, "empty data")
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
CALL OK(ALL(obj%MasterDimTag(2_I4B) .EQ. [2, 1]), "entry 2")

! Test 3: a list of entries, one column per entry
BLOCK
  INTEGER(I4B) :: dimtag(2, 3)
  dimtag = obj%MasterDimTag([1_I4B, 2_I4B, 3_I4B])
  CALL OK(ALL(dimtag(1, :) .EQ. 2_I4B), "list: dim")
  CALL OK(ALL(dimtag(2, :) .EQ. 1_I4B), "list: entity")
END BLOCK

! Test 4: all entries, shape (2, n)
BLOCK
  INTEGER(I4B), ALLOCATABLE :: dimtag(:, :)
  dimtag = obj%MasterDimTag(.FALSE.)
  CALL OK(ALL(SHAPE(dimtag) .EQ. [2, 8]), "all: shape (2, 8)")
  CALL OK(ALL(dimtag(1, :) .EQ. 2_I4B) .AND. &
          ALL(dimtag(2, :) .EQ. 1_I4B), "all: values")
END BLOCK

! Test 5: all entries, transposed, shape (n, 2)
BLOCK
  INTEGER(I4B), ALLOCATABLE :: dimtag(:, :)
  dimtag = obj%MasterDimTag(.TRUE.)
  CALL OK(ALL(SHAPE(dimtag) .EQ. [8, 2]), "transpose: shape (8, 2)")
  CALL OK(ALL(dimtag(:, 1) .EQ. 2_I4B) .AND. &
          ALL(dimtag(:, 2) .EQ. 1_I4B), "transpose: values")
END BLOCK

facetMesh => NULL()
cellMesh => NULL()
CALL obj%DEALLOCATE()
CALL dom%DEALLOCATE()
CALL meshfile%DEALLOCATE()
END PROGRAM main
