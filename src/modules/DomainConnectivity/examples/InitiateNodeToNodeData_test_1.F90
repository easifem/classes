!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Node to node map between two domains
!
! InitiateNodeToNodeData(domain1, domain2) maps each global node of
! domain1 to the global node of domain2 at the same point. Both
! domains are read from the same mesh file, so the map is the
! identity. GetNodeToNodePointer returns a pointer to the map.
!
! If domain1 and domain2 are the same object, the routine maps every
! node to itself without searching.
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
TYPE(FEDomain_) :: dom1, dom2
INTEGER(I4B) :: ii

CALL e%SetQuietMode(math%yes)

CALL meshfile%Initiate(filename=filename, mode="READ")
CALL meshfile%OPEN()
CALL dom1%Initiate(hdf5=meshfile, group="")
CALL dom2%Initiate(hdf5=meshfile, group="")

! Test 1: two domains of the same mesh give the identity map
BLOCK
  TYPE(DomainConnectivity_) :: obj
  INTEGER(I4B), POINTER :: n2n(:)

  CALL obj%InitiateNodeToNodeData(domain1=dom1, domain2=dom2)
  CALL OK(obj%isNodeToNode, "isNodeToNode is true")
  n2n => obj%GetNodeToNodePointer()
  CALL OK(SIZE(n2n) .EQ. 9_I4B, "size is the largest node number")
  CALL OK(ALL(n2n .EQ. [(ii, ii=1, 9)]), "identity map")
  n2n => NULL()
  CALL obj%DEALLOCATE()
END BLOCK

! Test 2: the same domain twice maps every node to itself
BLOCK
  TYPE(DomainConnectivity_) :: obj
  INTEGER(I4B), POINTER :: n2n(:)

  CALL obj%InitiateNodeToNodeData(domain1=dom1, domain2=dom1)
  n2n => obj%GetNodeToNodePointer()
  CALL OK(ALL(n2n .EQ. [(ii, ii=1, 9)]), "same domain: identity map")
  n2n => NULL()
  CALL obj%DEALLOCATE()
  CALL OK(.NOT. obj%isNodeToNode, "Deallocate resets isNodeToNode")
END BLOCK

CALL dom1%DEALLOCATE()
CALL dom2%DEALLOCATE()
CALL meshfile%DEALLOCATE()
END PROGRAM main
