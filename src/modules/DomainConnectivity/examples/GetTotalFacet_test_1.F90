!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Number of entries of the facet to cell data
!
! GetTotalFacet returns the number of entries of the facet to cell
! data: one per facet element. It returns 0 if the data is not
! initiated or after Deallocate.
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

! Test 1: no data
CALL OK(obj%GetTotalFacet() .EQ. 0_I4B, "no data")

CALL meshfile%Initiate(filename=filename, mode="READ")
CALL meshfile%OPEN()
CALL dom%Initiate(hdf5=meshfile, group="")
CALL dom%InitiateFacetElements()
facetMesh => dom%GetMeshPointer(DIM=1_I4B)
cellMesh => dom%GetMeshPointer(DIM=2_I4B)
CALL obj%InitiateFacetToCellData(facetMesh=facetMesh, &
                                 cellMesh=cellMesh, &
                                 DIM=2_I4B, isMaster=.TRUE.)

! Test 2: one entry per boundary line
CALL OK(obj%GetTotalFacet() .EQ. 8_I4B, "eight boundary lines")

! Test 3: zero after Deallocate
CALL obj%DEALLOCATE()
CALL OK(obj%GetTotalFacet() .EQ. 0_I4B, "after Deallocate")

facetMesh => NULL()
cellMesh => NULL()
CALL dom%DEALLOCATE()
CALL meshfile%DEALLOCATE()
END PROGRAM main
