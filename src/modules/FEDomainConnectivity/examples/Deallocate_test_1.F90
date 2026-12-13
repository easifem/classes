!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Deallocate a connectivity object and vectors of them
!
! obj%DEALLOCATE() frees the node to node and cell to cell maps and sets
! all flags to false. FEDomainConnectivityDeallocate does the same for
! each entry of a vector of FEDomainConnectivity_ or of
! FEDomainConnectivityPointer_, and then deallocates the vector.
!
! The maps are made from a domain to itself. The mesh B
! (two_quads_b.msh.txt) has two Quadrangle4 elements:
!
!   1 ---- 2 ---- 3
!   |  21  |  22  |
!   6 ---- 5 ---- 4

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_INFORMATION
USE FEDomain_Class, ONLY: FEDomain_
USE FEDomainConnectivity_Class, ONLY: FEDomainConnectivity_
USE FEDomainConnectivity_Class, ONLY: FEDomainConnectivityDeallocate
USE FEDomainConnectivity_Class, ONLY: FEDomainConnectivityPointer_
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE HDF5File_Class, ONLY: HDF5File_
USE MSHFile_Class, ONLY: MSHFile_
USE Test_Method, ONLY: OK

IMPLICIT NONE

TYPE(FEDomain_) :: dom
TYPE(HDF5File_) :: meshfile
INTEGER(I4B), POINTER :: intptr(:)

CALL e%SetQuietMode(EXCEPTION_INFORMATION, math%yes)

CALL MakeDomain("./meshdata/two_quads_b.msh.txt", &
                "Deallocate_test_1.h5", meshfile, dom)

! Test 1: a new object has no data
BLOCK
  TYPE(FEDomainConnectivity_) :: obj

  CALL OK(IsEmpty(obj), "new object: no data")
END BLOCK

! Test 2: Deallocate frees the maps and resets the flags
BLOCK
  TYPE(FEDomainConnectivity_) :: obj

  CALL obj%InitiateCellToCellData(domain1=dom, domain2=dom)
  CALL OK(obj%isNodeToNode .AND. obj%isCellToCell, &
          "Deallocate: maps are made")
  CALL obj%DEALLOCATE()
  CALL OK(IsEmpty(obj), "Deallocate: no data")

  ! the maps can be made again
  CALL obj%InitiateCellToCellData(domain1=dom, domain2=dom)
  intptr => obj%GetCellToCellPointer()
  CALL OK(ALL(intptr .EQ. [21, 22]), "Deallocate: map is made again")
  intptr => NULL()
  CALL obj%DEALLOCATE()
END BLOCK

! Test 3: deallocate a vector of FEDomainConnectivity_
BLOCK
  TYPE(FEDomainConnectivity_), ALLOCATABLE :: objs(:)

  ALLOCATE (objs(2))
  CALL objs(1)%InitiateNodeToNodeData(domain1=dom, domain2=dom)
  CALL objs(2)%InitiateCellToCellData(domain1=dom, domain2=dom)
  CALL FEDomainConnectivityDeallocate(objs)
  CALL OK(.NOT. ALLOCATED(objs), "vector: is deallocated")

  ! an unallocated vector is left as it is
  CALL FEDomainConnectivityDeallocate(objs)
  CALL OK(.NOT. ALLOCATED(objs), "vector: unallocated stays so")
END BLOCK

! Test 4: deallocate a vector of FEDomainConnectivityPointer_
BLOCK
  TYPE(FEDomainConnectivity_), TARGET :: obj1, obj2
  TYPE(FEDomainConnectivityPointer_), ALLOCATABLE :: ptrs(:)

  CALL obj1%InitiateCellToCellData(domain1=dom, domain2=dom)
  ALLOCATE (ptrs(2))
  ptrs(1)%ptr => obj1
  ptrs(2)%ptr => obj2
  CALL FEDomainConnectivityDeallocate(ptrs)
  CALL OK(.NOT. ALLOCATED(ptrs), "pointer vector: is deallocated")
  CALL OK(IsEmpty(obj1), "pointer vector: target data is freed")
END BLOCK

CALL dom%DEALLOCATE()
CALL meshfile%DEALLOCATE()
CALL DeleteFile("Deallocate_test_1.h5")

CONTAINS

!----------------------------------------------------------------------------
!                                                                   IsEmpty
!----------------------------------------------------------------------------

! True if obj has no flags set and no facet data. The map pointers are
! not checked: a pointer to a map that is not allocated is not defined.

FUNCTION IsEmpty(obj) RESULT(ans)
  TYPE(FEDomainConnectivity_), INTENT(IN) :: obj
  !! connectivity object
  LOGICAL(LGT) :: ans
  !! true if obj is empty

  ans = .NOT. (obj%isInitiated .OR. obj%isNodeToNode .OR. &
               obj%isCellToCell .OR. obj%isFacetToCell)
  ans = ans .AND. (obj%GetTotalFacet() .EQ. 0_I4B)
END FUNCTION IsEmpty

!----------------------------------------------------------------------------
!                                                                MakeDomain
!----------------------------------------------------------------------------

! Read a Gmsh text mesh, write it to an HDF5 file and read the domain.

SUBROUTINE MakeDomain(mshName, h5Name, h5file, outDom)
  CHARACTER(*), INTENT(IN) :: mshName
  !! Gmsh mesh file to read
  CHARACTER(*), INTENT(IN) :: h5Name
  !! HDF5 file to write
  TYPE(HDF5File_), INTENT(INOUT) :: h5file
  !! HDF5 mesh file
  TYPE(FEDomain_), INTENT(INOUT) :: outDom
  !! domain read from h5file

  TYPE(MSHFile_) :: source

  CALL source%Initiate(filename=mshName, STATUS="OLD", ACTION="READ")
  CALL source%OPEN()
  CALL source%READ()
  CALL h5file%Initiate(filename=h5Name, mode="NEW")
  CALL h5file%SetOverwriteStat(math%yes)
  CALL h5file%OPEN()
  CALL source%Export(hdf5=h5file, group="")
  CALL source%DEALLOCATE()
  CALL outDom%Initiate(h5file, "")
END SUBROUTINE MakeDomain

!----------------------------------------------------------------------------
!                                                                DeleteFile
!----------------------------------------------------------------------------

SUBROUTINE DeleteFile(filename)
  CHARACTER(*), INTENT(IN) :: filename
  !! file to delete

  INTEGER :: unitno

  OPEN (NEWUNIT=unitno, FILE=filename, STATUS="old", ACTION="read")
  CLOSE (unitno, STATUS="delete")
END SUBROUTINE DeleteFile

END PROGRAM main
