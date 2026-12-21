!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Set the coordinates of the nodes of a mesh
!
! SetNodeCoord replaces the coordinates of all nodes or of a list of nodes,
! or adds a contribution to them. After the call the search tree and the
! bounding box belong to the new coordinates.
!
! The mesh covers [0, 2] x [0, 1] with two Quadrangle4 elements. Only even
! node numbers are in use:
!
!    2 ---- 4 ---- 6
!    |  21  |  22  |
!   12 --- 10 ---- 8

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FEMesh_Class, ONLY: FEMesh_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE HDF5File_Class, ONLY: HDF5File_
USE MSHFile_Class, ONLY: MSHFile_
USE Test_Method, ONLY: OK

IMPLICIT NONE

CHARACTER(*), PARAMETER :: h5Name = "SetNodeCoord_test_1.h5"
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(FEMesh_) :: obj
TYPE(HDF5File_) :: meshfile
REAL(DFP) :: x0(3, 6), x1(3, 6)
INTEGER(I4B) :: nrow, ncol

CALL e%SetQuietMode(math%yes)
CALL MakeFile("./meshdata/two_quads_sparse.msh.txt", h5Name, meshfile)
CALL obj%Initiate(hdf5=meshfile, DIM=2_I4B)
CALL obj%GetNodeCoord(nodeCoord=x0, nrow=nrow, ncol=ncol)

! Test 1: move all nodes by (10, 0); the search tree was made before
BLOCK
  REAL(DFP) :: x(3), xmin, xmax
  INTEGER(I4B) :: node

  CALL obj%GetNearestNode(qv=[0.0_DFP, 0.0_DFP], x=x, globalNode=node)
  CALL OK(node .EQ. 12_I4B, "before: nearest node of (0, 0)")

  x1 = x0
  x1(1, :) = x1(1, :) + 10.0_DFP
  CALL obj%SetNodeCoord(nodeCoord=x1)
  CALL CheckCoord(x1, "all nodes")

  CALL obj%GetNearestNode(qv=[0.0_DFP, 1.0_DFP], x=x, globalNode=node)
  CALL OK(node .EQ. 2_I4B, "all nodes: nearest node of (0, 1)")
  CALL OK(ABS(x(1) - 10.0_DFP) .LT. tol, "all nodes: nearest coordinates")
  CALL obj%GetNearestNode(qv=[12.0_DFP, 0.0_DFP], x=x, globalNode=node)
  CALL OK(node .EQ. 8_I4B, "all nodes: nearest node of (12, 0)")

  CALL obj%GetParam(minX=xmin, maxX=xmax)
  CALL OK(ABS(xmin - 10.0_DFP) + ABS(xmax - 12.0_DFP) .LT. tol, &
          "all nodes: bounding box")
END BLOCK

! Test 2: add a contribution to all nodes
BLOCK
  REAL(DFP) :: dx(3, 6)

  dx = 0.0_DFP
  dx(1, :) = 5.0_DFP
  CALL obj%SetNodeCoord(nodeCoord=dx, scale=-2.0_DFP, &
                        addContribution=math%yes)
  CALL CheckCoord(x0, "add to all nodes")
END BLOCK

! Test 3: a list of global nodes, the third row is not used
BLOCK
  REAL(DFP) :: y(3, 2)

  y(:, 1) = [0.5_DFP, 2.0_DFP, 9.0_DFP]
  y(:, 2) = [3.0_DFP, 4.0_DFP, 9.0_DFP]
  CALL obj%SetNodeCoord(nodeCoord=y, globalNode=[4_I4B, 12_I4B])
  x1 = x0
  x1(1:2, 2) = y(1:2, 1)
  x1(1:2, 6) = y(1:2, 2)
  CALL CheckCoord(x1, "list of nodes")
END BLOCK

! Test 4: add to a list of local nodes, with nsd rows only
BLOCK
  REAL(DFP) :: y(2, 1)

  y(:, 1) = [1.0_DFP, 2.0_DFP]
  CALL obj%SetNodeCoord(nodeCoord=y, globalNode=[6_I4B], islocal=math%yes, &
                        scale=2.0_DFP, addContribution=math%yes)
  x1(1:2, 6) = x1(1:2, 6) + 2.0_DFP * y(:, 1)
  CALL CheckCoord(x1, "add to a list of local nodes")
END BLOCK

CALL obj%DEALLOCATE()
CALL meshfile%DEALLOCATE()
CALL DeleteFile(h5Name)

CONTAINS

!----------------------------------------------------------------------------
!                                                                 CheckCoord
!----------------------------------------------------------------------------

! Compare the coordinates of all nodes of obj.

SUBROUTINE CheckCoord(expected, msg)
  REAL(DFP), INTENT(IN) :: expected(:, :)
  !! expected coordinates
  CHARACTER(*), INTENT(IN) :: msg
  !! message

  REAL(DFP) :: xij(3, 6)

  CALL obj%GetNodeCoord(nodeCoord=xij, nrow=nrow, ncol=ncol)
  CALL OK(ALL(ABS(xij - expected) .LT. tol), msg)
END SUBROUTINE CheckCoord

!----------------------------------------------------------------------------
!                                                                  MakeFile
!----------------------------------------------------------------------------

! Read a Gmsh text mesh and write it to an HDF5 file, left open.

SUBROUTINE MakeFile(mshName, h5Name, meshfile)
  CHARACTER(*), INTENT(IN) :: mshName
  !! Gmsh mesh file to read
  CHARACTER(*), INTENT(IN) :: h5Name
  !! HDF5 file to write
  TYPE(HDF5File_), INTENT(INOUT) :: meshfile
  !! HDF5 mesh file

  TYPE(MSHFile_) :: source

  CALL source%Initiate(filename=mshName, STATUS="OLD", ACTION="READ")
  CALL source%OPEN()
  CALL source%READ()
  CALL meshfile%Initiate(filename=h5Name, mode="NEW")
  CALL meshfile%SetOverwriteStat(math%yes)
  CALL meshfile%OPEN()
  CALL source%Export(hdf5=meshfile, group="")
  CALL source%DEALLOCATE()
END SUBROUTINE MakeFile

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
