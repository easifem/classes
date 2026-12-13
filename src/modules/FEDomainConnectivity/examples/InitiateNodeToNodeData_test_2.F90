!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Node to node map between two meshes
!
! InitiateNodeToNodeData(mesh1, mesh2) maps each node of mesh1 to the
! node of mesh2 at the same place. nodeToNode(i) is the global node of
! mesh2 at global node i of mesh1, or zero if mesh2 has no node there.
!
! The meshes are the cell meshes (dimension 2) of two domains. Both
! cover [0, 2] x [0, 1] with two Quadrangle4 elements, but their node
! numbers differ:
!
!   Mesh A                      Mesh B
!   5 ---- 7 ---- 9             1 ---- 2 ---- 3
!   | 101  | 205  |             |  21  |  22  |
!   1 ---- 2 ---- 4             6 ---- 5 ---- 4

PROGRAM main
USE AbstractMesh_Class, ONLY: AbstractMesh_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_INFORMATION
USE FEDomain_Class, ONLY: FEDomain_
USE FEDomainConnectivity_Class, ONLY: FEDomainConnectivity_
USE GlobalData, ONLY: I4B
USE HDF5File_Class, ONLY: HDF5File_
USE MSHFile_Class, ONLY: MSHFile_
USE Test_Method, ONLY: OK

IMPLICIT NONE

TYPE(FEDomain_), TARGET :: domA, domB
TYPE(HDF5File_) :: fileA, fileB
TYPE(FEDomainConnectivity_) :: obj
CLASS(AbstractMesh_), POINTER :: meshA, meshB
INTEGER(I4B), POINTER :: nodeToNode(:)

CALL e%SetQuietMode(EXCEPTION_INFORMATION, math%yes)

CALL MakeDomain("./meshdata/two_quads_a.msh.txt", &
                "InitiateNodeToNodeData_test_2_a.h5", fileA, domA)
CALL MakeDomain("./meshdata/two_quads_b.msh.txt", &
                "InitiateNodeToNodeData_test_2_b.h5", fileB, domB)
meshA => domA%GetMeshPointer()
meshB => domB%GetMeshPointer()

! Test 1: map from mesh A to mesh B
BLOCK
  INTEGER(I4B), PARAMETER :: expected(9) = [6, 5, 0, 4, 1, 0, 2, 0, 3]

  CALL obj%InitiateNodeToNodeData(mesh1=meshA, mesh2=meshB)
  CALL OK(obj%isNodeToNode, "A to B: isNodeToNode is set")

  nodeToNode => obj%GetNodeToNodePointer()
  CALL OK(SIZE(nodeToNode) .EQ. 9_I4B, "A to B: size is max node of A")
  IF (SIZE(nodeToNode) .EQ. 9_I4B) THEN
    CALL OK(ALL(nodeToNode .EQ. expected), "A to B: node map")
  END IF
  nodeToNode => NULL()
END BLOCK

! Test 2: map from mesh B to mesh A
BLOCK
  INTEGER(I4B), PARAMETER :: expected(6) = [5, 7, 9, 4, 2, 1]

  CALL obj%DEALLOCATE()
  CALL obj%InitiateNodeToNodeData(mesh1=meshB, mesh2=meshA)
  nodeToNode => obj%GetNodeToNodePointer()
  CALL OK(SIZE(nodeToNode) .EQ. 6_I4B, "B to A: size is max node of B")
  IF (SIZE(nodeToNode) .EQ. 6_I4B) THEN
    CALL OK(ALL(nodeToNode .EQ. expected), "B to A: node map")
  END IF
  nodeToNode => NULL()
END BLOCK

! Test 3: a mesh mapped to itself gives the identity on its nodes
BLOCK
  INTEGER(I4B), PARAMETER :: expected(6) = [1, 2, 3, 4, 5, 6]

  CALL obj%DEALLOCATE()
  CALL obj%InitiateNodeToNodeData(mesh1=meshB, mesh2=meshB)
  nodeToNode => obj%GetNodeToNodePointer()
  CALL OK(SIZE(nodeToNode) .EQ. 6_I4B, "B to B: size")
  IF (SIZE(nodeToNode) .EQ. 6_I4B) THEN
    CALL OK(ALL(nodeToNode .EQ. expected), "B to B: identity map")
  END IF
  nodeToNode => NULL()
END BLOCK

meshA => NULL()
meshB => NULL()
CALL obj%DEALLOCATE()
CALL domA%DEALLOCATE()
CALL domB%DEALLOCATE()
CALL fileA%DEALLOCATE()
CALL fileB%DEALLOCATE()
CALL DeleteFile("InitiateNodeToNodeData_test_2_a.h5")
CALL DeleteFile("InitiateNodeToNodeData_test_2_b.h5")

CONTAINS

!----------------------------------------------------------------------------
!                                                                MakeDomain
!----------------------------------------------------------------------------

! Read a Gmsh text mesh, write it to an HDF5 file and read the domain.

SUBROUTINE MakeDomain(mshName, h5Name, meshfile, dom)
  CHARACTER(*), INTENT(IN) :: mshName
  !! Gmsh mesh file to read
  CHARACTER(*), INTENT(IN) :: h5Name
  !! HDF5 file to write
  TYPE(HDF5File_), INTENT(INOUT) :: meshfile
  !! HDF5 mesh file
  TYPE(FEDomain_), TARGET, INTENT(INOUT) :: dom
  !! domain read from meshfile

  TYPE(MSHFile_) :: source

  CALL source%Initiate(filename=mshName, STATUS="OLD", ACTION="READ")
  CALL source%OPEN()
  CALL source%READ()
  CALL meshfile%Initiate(filename=h5Name, mode="NEW")
  CALL meshfile%SetOverwriteStat(math%yes)
  CALL meshfile%OPEN()
  CALL source%Export(hdf5=meshfile, group="")
  CALL source%DEALLOCATE()
  CALL dom%Initiate(meshfile, "")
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
