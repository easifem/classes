!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Node to node map between the meshes of two domains
!
! InitiateNodeToNodeData(domain1, domain2, dim1, dim2) maps the nodes
! that lie in the overlap of the mesh of dimension dim1 in domain1
! and the mesh of dimension dim2 in domain2. Here both are the
! surface meshes of two domains read from the same file, so the map
! is the identity.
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
TYPE(DomainConnectivity_) :: obj
INTEGER(I4B), POINTER :: n2n(:)
INTEGER(I4B) :: ii

CALL e%SetQuietMode(math%yes)

CALL meshfile%Initiate(filename=filename, mode="READ")
CALL meshfile%OPEN()
CALL dom1%Initiate(hdf5=meshfile, group="")
CALL dom2%Initiate(hdf5=meshfile, group="")

! Test 1: surface mesh to surface mesh gives the identity map
CALL obj%InitiateNodeToNodeData(domain1=dom1, domain2=dom2, &
                                dim1=2_I4B, dim2=2_I4B)
CALL OK(obj%isNodeToNode, "isNodeToNode is true")
n2n => obj%GetNodeToNodePointer()
CALL OK(SIZE(n2n) .EQ. 9_I4B, "size is the largest node of mesh1")
CALL OK(ALL(n2n .EQ. [(ii, ii=1, 9)]), "identity map")
n2n => NULL()

! Test 2: curve mesh to curve mesh maps only the eight boundary nodes.
! Node 9 is inside the bounding box, but it is not a node of the curves.
CALL obj%DEALLOCATE()
CALL obj%InitiateNodeToNodeData(domain1=dom1, domain2=dom2, &
                                dim1=1_I4B, dim2=1_I4B)
n2n => obj%GetNodeToNodePointer()
CALL OK(SIZE(n2n) .EQ. 8_I4B, "curves: size is the largest node of mesh1")
CALL OK(ALL(n2n .EQ. [(ii, ii=1, 8)]), "curves: identity map")
n2n => NULL()

! Test 3: surface mesh to curve mesh, node 9 has no match
CALL obj%DEALLOCATE()
CALL obj%InitiateNodeToNodeData(domain1=dom1, domain2=dom2, &
                                dim1=2_I4B, dim2=1_I4B)
n2n => obj%GetNodeToNodePointer()
CALL OK(SIZE(n2n) .EQ. 9_I4B, "surface to curves: size")
CALL OK(ALL(n2n(1:8) .EQ. [(ii, ii=1, 8)]), "surface to curves: boundary")
CALL OK(n2n(9) .EQ. 0_I4B, "surface to curves: node 9 has no match")
n2n => NULL()

CALL obj%DEALLOCATE()
CALL dom1%DEALLOCATE()
CALL dom2%DEALLOCATE()
CALL meshfile%DEALLOCATE()
END PROGRAM main
