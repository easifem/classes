!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Node numbers and coordinates when the node numbers have gaps
!
! A domain is a collection of meshes. The methods of the domain use the mesh
! of dimension nsd, here the surface mesh. The test checks that the numbers
! and the coordinates of the nodes agree for two meshes of [0, 2] x [0, 1]:
!
!   two_quads_a                     two_quads_sparse
!   5 ---- 7 ---- 9                 2 ---- 4 ---- 6
!   | 101  | 205  |                 |  21  |  22  |
!   1 ---- 2 ---- 4                12 --- 10 ---- 8
!
! - two_quads_a has nine nodes in the file. Nodes 3, 6 and 8 are in no
!   surface element, so the surface mesh has six nodes.
! - two_quads_sparse has only even node numbers.

PROGRAM main
USE BaseType, ONLY: BoundingBox_
USE BaseType, ONLY: math => TypeMathOpt
USE BoundingBox_Method, ONLY: BoundingBoxInitiate => Initiate
USE ExceptionHandler_Class, ONLY: e
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE HDF5File_Class, ONLY: HDF5File_
USE MSHFile_Class, ONLY: MSHFile_
USE SortUtility, ONLY: Sort
USE Test_Method, ONLY: OK

IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
! nodes and their coordinates, sorted by node number
INTEGER(I4B), PARAMETER :: nodesA(6) = [1, 2, 4, 5, 7, 9]
REAL(DFP), PARAMETER :: coordA(2, 6) = RESHAPE( &
                        [0.0_DFP, 0.0_DFP, 1.0_DFP, 0.0_DFP, &
                         2.0_DFP, 0.0_DFP, 0.0_DFP, 1.0_DFP, &
                         1.0_DFP, 1.0_DFP, 2.0_DFP, 1.0_DFP], [2, 6])
INTEGER(I4B), PARAMETER :: nodesS(6) = [2, 4, 6, 8, 10, 12]
REAL(DFP), PARAMETER :: coordS(2, 6) = RESHAPE( &
                        [0.0_DFP, 1.0_DFP, 1.0_DFP, 1.0_DFP, &
                         2.0_DFP, 1.0_DFP, 2.0_DFP, 0.0_DFP, &
                         1.0_DFP, 0.0_DFP, 0.0_DFP, 0.0_DFP], [2, 6])

CALL e%SetQuietMode(math%yes)

! Test 1: nodes that are in no element
CALL CheckDomain("two_quads_a", nodesA, coordA, [4_I4B, 9_I4B])

! Test 2: even node numbers
CALL CheckDomain("two_quads_sparse", nodesS, coordS, [6_I4B, 8_I4B])

CONTAINS

!----------------------------------------------------------------------------
!                                                                CheckDomain
!----------------------------------------------------------------------------

! Compare the numbers and the coordinates of all nodes of a domain.

SUBROUTINE CheckDomain(name, nodes, coord, right)
  CHARACTER(*), INTENT(IN) :: name
  !! mesh file in meshdata, without the extension
  INTEGER(I4B), INTENT(IN) :: nodes(:)
  !! node numbers of the surface mesh, increasing
  REAL(DFP), INTENT(IN) :: coord(:, :)
  !! coordinates of the nodes
  INTEGER(I4B), INTENT(IN) :: right(2)
  !! the two nodes with x = 2

  TYPE(FEDomain_) :: dom
  TYPE(HDF5File_) :: meshfile
  TYPE(BoundingBox_) :: box
  CHARACTER(:), ALLOCATABLE :: h5Name
  REAL(DFP), ALLOCATABLE :: xij(:, :)
  INTEGER(I4B), ALLOCATABLE :: nptrs(:)
  REAL(DFP) :: x(3), y(3), xx(3, 6), yy(3, 1)
  INTEGER(I4B) :: ii, tnodes, node, node1(1), nrow, ncol
  LOGICAL :: isok(6)

  h5Name = "GetNodeCoord_test_2_"//name//".h5"
  CALL MakeDomain("./meshdata/"//name//".msh.txt", h5Name, meshfile, dom)
  tnodes = SIZE(nodes)

  CALL OK(dom%GetTotalNodes() .EQ. tnodes, name//": number of nodes")
  CALL dom%GetNodeCoord(nodeCoord=xij)
  CALL OK(SIZE(xij, 2) .EQ. tnodes, name//": number of columns")
  IF (SIZE(xij, 2) .EQ. tnodes) THEN
    CALL OK(ALL(ABS(xij(1:2, :) - coord) .LT. tol), name//": all nodes")
  END IF

  DO ii = 1, tnodes
    isok(ii) = dom%GetGlobalNodeNumber(dom%GetLocalNodeNumber(nodes(ii))) &
               .EQ. nodes(ii)
  END DO
  CALL OK(ALL(isok), name//": local and global numbers are inverse")
  CALL OK(ALL(dom%GetGlobalNodeNumber([(ii, ii=1, tnodes)]) .EQ. nodes), &
          name//": global numbers of all nodes")

  x = 0.0_DFP
  DO ii = 1, tnodes
    CALL dom%GetNodeCoord(nodeCoord=x, tsize=nrow, globalNode=nodes(ii))
    isok(ii) = ALL(ABS(x(1:2) - coord(:, ii)) .LT. tol)
  END DO
  CALL OK(ALL(isok), name//": coordinates of one node")

  CALL dom%GetNodeCoord(nodeCoord=xx, nrow=nrow, ncol=ncol, &
                        globalNode=nodes)
  CALL OK(ALL(ABS(xx(1:2, :) - coord) .LT. tol), &
          name//": coordinates of a list of nodes")

  DO ii = 1, tnodes
    x(1:2) = coord(:, ii) + 0.1_DFP
    CALL dom%GetNearestNode(qv=x(1:2), x=y, globalNode=node)
    isok(ii) = (node .EQ. nodes(ii)) .AND. &
               ALL(ABS(y(1:2) - coord(:, ii)) .LT. tol)
  END DO
  CALL OK(ALL(isok), name//": nearest node")

  DO ii = 1, tnodes
    x(1:2) = coord(:, ii) + 0.1_DFP
    CALL dom%GetNearestNode(qv=x(1:2), x=yy, globalNode=node1, nn=1_I4B)
    isok(ii) = node1(1) .EQ. nodes(ii)
  END DO
  CALL OK(ALL(isok), name//": list of nearest nodes")

  CALL BoundingBoxInitiate(obj=box, nsd=3_I4B, &
                           lim=[1.5_DFP, 2.5_DFP, -0.1_DFP, 1.1_DFP, &
                                -0.1_DFP, 0.1_DFP])
  CALL dom%GetNptrsInBox(box=box, nptrs=nptrs)
  CALL OK(SIZE(nptrs) .EQ. 2, name//": number of nodes in a box")
  IF (SIZE(nptrs) .EQ. 2) THEN
    CALL OK(ALL(Sort(nptrs) .EQ. right), name//": nodes in a box")
  END IF

  CALL OK(dom%IsNodePresent(nodes(6)), name//": node is present")
  CALL OK(.NOT. dom%IsNodePresent(3_I4B), name//": node 3 is not present")

  CALL dom%DEALLOCATE()
  CALL meshfile%DEALLOCATE()
  CALL DeleteFile(h5Name)
END SUBROUTINE CheckDomain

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
  TYPE(FEDomain_), INTENT(INOUT) :: dom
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
