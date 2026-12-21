!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Select the mesh of the node methods with dim
!
! The node methods of a domain use the mesh of dimension nsd. With dim they
! use another mesh of the domain. The mesh two_quads_a has nodes 3, 6 and 8
! only in the point mesh:
!
!                        8 (3,2)
!   5 ---- 7 ---- 9      6 (3,1)
!   | 101  | 205  |
!   1 ---- 2 ---- 4      3 (3,0)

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

CHARACTER(*), PARAMETER :: h5Name = "GetNodeCoord_test_3.h5"
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP), PARAMETER :: coord(2, 3) = RESHAPE( &
                        [3.0_DFP, 0.0_DFP, 3.0_DFP, 1.0_DFP, &
                         3.0_DFP, 2.0_DFP], [2, 3])
TYPE(FEDomain_) :: dom
TYPE(HDF5File_) :: meshfile

CALL e%SetQuietMode(math%yes)
CALL MakeDomain("./meshdata/two_quads_a.msh.txt", h5Name, meshfile, dom)

! Test 1: coordinates of nodes of the point mesh
BLOCK
  REAL(DFP) :: x(3), xx(3, 3)
  INTEGER(I4B) :: tsize, nrow, ncol

  CALL dom%GetNodeCoord(nodeCoord=x, tsize=tsize, globalNode=8_I4B, &
                        dim=0_I4B)
  CALL OK(tsize .EQ. 2_I4B, "one node: nsd values")
  CALL OK(ALL(ABS(x(1:2) - coord(:, 3)) .LT. tol), "one node")

  CALL dom%GetNodeCoord(nodeCoord=xx, nrow=nrow, ncol=ncol, &
                        globalNode=[3_I4B, 6_I4B, 8_I4B], dim=0_I4B)
  CALL OK(nrow .EQ. 2_I4B .AND. ncol .EQ. 3_I4B, "list of nodes: size")
  CALL OK(ALL(ABS(xx(1:2, :) - coord) .LT. tol), "list of nodes")
END BLOCK

! Test 2: numbers of the nodes of the point mesh
BLOCK
  CALL OK(dom%GetLocalNodeNumber(8_I4B, dim=0_I4B) .EQ. 8_I4B, &
          "local number")
  CALL OK(ALL(dom%GetLocalNodeNumber([3_I4B, 9_I4B], dim=0_I4B) &
              .EQ. [3, 9]), "list of local numbers")
  CALL OK(dom%GetGlobalNodeNumber(8_I4B, dim=0_I4B) .EQ. 8_I4B, &
          "global number")
  CALL OK(ALL(dom%GetGlobalNodeNumber([3_I4B, 9_I4B], dim=0_I4B) &
              .EQ. [3, 9]), "list of global numbers")
END BLOCK

! Test 3: the nearest node depends on the mesh
BLOCK
  REAL(DFP) :: x(3), xx(3, 2)
  INTEGER(I4B) :: node, nodes(2)

  CALL dom%GetNearestNode(qv=[3.0_DFP, 1.9_DFP], x=x, globalNode=node)
  CALL OK(node .EQ. 9_I4B, "nearest node of the surface mesh")

  CALL dom%GetNearestNode(qv=[3.0_DFP, 1.9_DFP], x=x, globalNode=node, &
                          dim=0_I4B)
  CALL OK(node .EQ. 8_I4B, "nearest node of the point mesh")
  CALL OK(ALL(ABS(x(1:2) - coord(:, 3)) .LT. tol), &
          "nearest node of the point mesh: coordinates")

  CALL dom%GetNearestNode(qv=[3.0_DFP, 1.9_DFP], x=xx, globalNode=nodes, &
                          nn=2_I4B, dim=0_I4B)
  CALL OK(ALL(Sort(nodes) .EQ. [6, 8]), "two nodes of the point mesh")
END BLOCK

! Test 4: nodes in a box
BLOCK
  TYPE(BoundingBox_) :: box
  INTEGER(I4B), ALLOCATABLE :: nptrs(:)
  INTEGER(I4B) :: buf(9), tnodes

  CALL BoundingBoxInitiate(obj=box, nsd=3_I4B, &
                           lim=[1.9_DFP, 3.1_DFP, 0.9_DFP, 1.1_DFP, &
                                -0.1_DFP, 0.1_DFP])
  CALL dom%GetNptrsInBox(box=box, nptrs=nptrs)
  CALL OK(SIZE(nptrs) .EQ. 1, "box: one node of the surface mesh")
  CALL OK(nptrs(1) .EQ. 9_I4B, "box: node 9")

  CALL dom%GetNptrsInBox(box=box, nptrs=nptrs, dim=0_I4B)
  CALL OK(SIZE(nptrs) .EQ. 2, "box: two nodes of the point mesh")
  CALL OK(ALL(Sort(nptrs) .EQ. [6, 9]), "box: nodes 6 and 9")

  CALL dom%GetNptrsInBox_(box=box, nptrs=buf, tnodes=tnodes, dim=0_I4B)
  CALL OK(tnodes .EQ. 2_I4B, "box without allocation")
END BLOCK

CALL dom%DEALLOCATE()
CALL meshfile%DEALLOCATE()
CALL DeleteFile(h5Name)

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
