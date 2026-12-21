!> author: Vikas Sharma, Ph. D.
! date: 2026-12-19
! summary: Coordinates of a domain whose file lists the nodes backwards
!
! A Gmsh file can list the nodes in any order. The HDF5 mesh file keeps
! this order and stores in local_nptrs the column of each node. The
! domain must return the coordinates of the global node asked for.
!
! The mesh covers [0, 2] x [0, 1] with two Quadrangle4 elements. The
! file lists the nodes from 6 to 1:
!
!   1 ---- 2 ---- 3
!   |  21  |  22  |
!   6 ---- 5 ---- 4

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_INFORMATION
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE HDF5File_Class, ONLY: HDF5File_
USE MSHFile_Class, ONLY: MSHFile_
USE Test_Method, ONLY: OK

IMPLICIT NONE

CHARACTER(*), PARAMETER :: h5Name = "Import_test_1.h5"
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP), PARAMETER :: expected(2, 6) = RESHAPE( &
                        [0.0_DFP, 1.0_DFP, 1.0_DFP, 1.0_DFP, &
                         2.0_DFP, 1.0_DFP, 2.0_DFP, 0.0_DFP, &
                         1.0_DFP, 0.0_DFP, 0.0_DFP, 0.0_DFP], [2, 6])
TYPE(FEDomain_) :: obj
TYPE(HDF5File_) :: meshfile

CALL e%SetQuietMode(EXCEPTION_INFORMATION, math%yes)

CALL MakeFile("./meshdata/two_quads_reversed.msh.txt", h5Name, meshfile)
CALL obj%Initiate(meshfile, "")
CALL meshfile%DEALLOCATE()
CALL DeleteFile(h5Name)

! Test 1: coordinates of all nodes
BLOCK
  REAL(DFP), ALLOCATABLE :: xij(:, :)

  CALL obj%GetNodeCoord(nodeCoord=xij)
  CALL OK(SIZE(xij, 2) .EQ. 6, "all nodes: number of columns")
  CALL OK(ALL(ABS(xij(1:2, :) - expected) .LT. tol), "all nodes")
END BLOCK

! Test 2: coordinates of one node
BLOCK
  REAL(DFP) :: x(3)
  INTEGER(I4B) :: tsize

  x = 0.0_DFP
  CALL obj%GetNodeCoord(nodeCoord=x, tsize=tsize, globalNode=1_I4B)
  CALL OK(ALL(ABS(x(1:2) - expected(:, 1)) .LT. tol), "node 1")
END BLOCK

! Test 3: the node nearest to (1.9, 0.1) is node 4
BLOCK
  REAL(DFP) :: x(3)
  INTEGER(I4B) :: node

  CALL obj%GetNearestNode(qv=[1.9_DFP, 0.1_DFP], x=x, globalNode=node)
  CALL OK(node .EQ. 4_I4B, "nearest node")
END BLOCK

CALL obj%DEALLOCATE()

CONTAINS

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
