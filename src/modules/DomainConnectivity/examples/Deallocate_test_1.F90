!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Deallocate a domain connectivity object and vectors of them
!
! obj%Deallocate() frees the data and sets the flags isNodeToNode,
! isCellToCell and isFacetToCell to false.
! DomainConnectivityDeallocate(obj) frees a vector of
! DomainConnectivity_ or of DomainConnectivityPointer_. For the
! pointer vector it also deallocates the data of each target and
! nullifies the pointers.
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
USE DomainConnectivity_Class, ONLY: DomainConnectivityDeallocate
USE DomainConnectivity_Class, ONLY: DomainConnectivityPointer_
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
CLASS(AbstractMesh_), POINTER :: facetMesh, cellMesh

CALL e%SetQuietMode(math%yes)

CALL meshfile%Initiate(filename=filename, mode="READ")
CALL meshfile%OPEN()
CALL dom%Initiate(hdf5=meshfile, group="")
CALL dom%InitiateFacetElements()
facetMesh => dom%GetMeshPointer(DIM=1_I4B)
cellMesh => dom%GetMeshPointer(DIM=2_I4B)

! Test 1: Deallocate frees the data and resets the flags
BLOCK
  TYPE(DomainConnectivity_) :: obj

  CALL obj%InitiateNodeToNodeData(domain1=dom, domain2=dom)
  CALL obj%InitiateFacetToCellData(facetMesh=facetMesh, &
                                   cellMesh=cellMesh, &
                                   DIM=2_I4B, isMaster=.TRUE.)
  CALL obj%DEALLOCATE()
  CALL OK(.NOT. obj%isNodeToNode, "isNodeToNode is false")
  CALL OK(.NOT. obj%isFacetToCell, "isFacetToCell is false")
  CALL OK(.NOT. obj%isCellToCell, "isCellToCell is false")
  CALL OK(obj%GetTotalFacet() .EQ. 0_I4B, "no facet data")
END BLOCK

! Test 2: the object can be initiated again after Deallocate
BLOCK
  TYPE(DomainConnectivity_) :: obj

  CALL obj%InitiateFacetToCellData(facetMesh=facetMesh, &
                                   cellMesh=cellMesh, &
                                   DIM=2_I4B, isMaster=.TRUE.)
  CALL obj%DEALLOCATE()
  CALL obj%InitiateFacetToCellData(facetMesh=facetMesh, &
                                   cellMesh=cellMesh, &
                                   DIM=2_I4B, isMaster=.TRUE.)
  CALL OK(obj%GetTotalFacet() .EQ. 8_I4B, "initiate again")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 3: a vector of objects
BLOCK
  TYPE(DomainConnectivity_), ALLOCATABLE :: vec(:)

  ALLOCATE (vec(2))
  CALL vec(1)%InitiateFacetToCellData(facetMesh=facetMesh, &
                                      cellMesh=cellMesh, &
                                      DIM=2_I4B, isMaster=.TRUE.)
  CALL DomainConnectivityDeallocate(vec)
  CALL OK(.NOT. ALLOCATED(vec), "vector is deallocated")

  ! an unallocated vector is left as it is
  CALL DomainConnectivityDeallocate(vec)
  CALL OK(.NOT. ALLOCATED(vec), "unallocated vector")
END BLOCK

! Test 4: a vector of pointers
BLOCK
  TYPE(DomainConnectivityPointer_), ALLOCATABLE :: vec(:)
  TYPE(DomainConnectivity_), TARGET :: target1

  CALL target1%InitiateFacetToCellData(facetMesh=facetMesh, &
                                       cellMesh=cellMesh, &
                                       DIM=2_I4B, isMaster=.TRUE.)
  ALLOCATE (vec(2))
  vec(1)%ptr => target1
  CALL DomainConnectivityDeallocate(vec)
  CALL OK(.NOT. ALLOCATED(vec), "pointer vector is deallocated")
  CALL OK(target1%GetTotalFacet() .EQ. 0_I4B, &
          "data of the target is freed")
END BLOCK

facetMesh => NULL()
cellMesh => NULL()
CALL dom%DEALLOCATE()
CALL meshfile%DEALLOCATE()
END PROGRAM main
