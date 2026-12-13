!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Get node coordinates of the domain
!
! GetNodeCoord returns the coordinates of all nodes, of the nodes of
! a mesh, of a list of nodes, or of one node. The number of rows is
! always nsd. GetNodeCoordPointer returns a pointer to the node
! coordinates of the domain.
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
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_INFORMATION
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE HDF5File_Class, ONLY: HDF5File_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = &
  "./meshdata/very_small_quad4_mesh.h5"
REAL(DFP), PARAMETER :: tol = 1.0E-8_DFP
TYPE(HDF5File_) :: meshfile
TYPE(FEDomain_) :: obj

CALL e%SetQuietMode(EXCEPTION_INFORMATION, math%yes)

CALL meshfile%Initiate(filename=filename, mode="READ")
CALL meshfile%OPEN()
CALL obj%Initiate(hdf5=meshfile, group="")

! Test 1: all nodes of the domain, with allocation
BLOCK
  REAL(DFP), ALLOCATABLE :: xij(:, :)
  CALL obj%GetNodeCoord(nodeCoord=xij)
  CALL OK(SIZE(xij, 1) .EQ. 2_I4B, "all nodes: nsd rows")
  CALL OK(SIZE(xij, 2) .EQ. 9_I4B, "all nodes: columns")
  CALL OK(ALL(ABS(xij(1:2, 9) - 0.5_DFP) .LT. tol), "node 9")
END BLOCK

! Test 2: nodes of the curve mesh, with allocation
BLOCK
  REAL(DFP), ALLOCATABLE :: xij(:, :)
  CALL obj%GetNodeCoord(nodeCoord=xij, dim=1_I4B)
  CALL OK(SIZE(xij, 1) .EQ. 2_I4B, "curve mesh: nsd rows")
  CALL OK(SIZE(xij, 2) .EQ. 8_I4B, "curve mesh: columns")
  CALL OK(ALL(ABS(xij(1:2, 8) - [1.0_DFP, 0.5_DFP]) .LT. tol), &
          "curve mesh: last node is node 8")
END BLOCK

! Test 3: a list of nodes
BLOCK
  REAL(DFP) :: xx(3, 10)
  INTEGER(I4B) :: nrow, ncol
  CALL obj%GetNodeCoord(nodeCoord=xx, nrow=nrow, ncol=ncol, &
                        globalNode=[4_I4B, 9_I4B])
  CALL OK(nrow .EQ. 2_I4B .AND. ncol .EQ. 2_I4B, "nrow and ncol")
  CALL OK(ALL(ABS(xx(1:2, 1) - 1.0_DFP) .LT. tol), "node 4")
  CALL OK(ALL(ABS(xx(1:2, 2) - 0.5_DFP) .LT. tol), "node 9")
END BLOCK

! Test 4: one node
BLOCK
  REAL(DFP) :: x(3)
  INTEGER(I4B) :: tsize
  CALL obj%GetNodeCoord(nodeCoord=x, tsize=tsize, globalNode=6_I4B)
  CALL OK(tsize .EQ. 2_I4B, "one node: tsize")
  CALL OK(ALL(ABS(x(1:2) - [0.5_DFP, 1.0_DFP]) .LT. tol), "node 6")
END BLOCK

! Test 5: all nodes and the nodes of a mesh, without allocation
BLOCK
  REAL(DFP) :: buf(3, 20)
  INTEGER(I4B) :: nrow, ncol
  CALL obj%GetNodeCoord(nodeCoord=buf, nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 2_I4B .AND. ncol .EQ. 9_I4B, &
          "all nodes without allocation: nrow and ncol")
  CALL OK(ALL(ABS(buf(1:2, 9) - 0.5_DFP) .LT. tol), &
          "all nodes without allocation: node 9")
  CALL obj%GetNodeCoord(nodeCoord=buf, nrow=nrow, ncol=ncol, &
                        dim=1_I4B)
  CALL OK(nrow .EQ. 2_I4B .AND. ncol .EQ. 8_I4B, &
          "nodes of the curve mesh without allocation")
END BLOCK

! Test 6: GetNodeCoordPointer
BLOCK
  REAL(DFP), POINTER :: ptr(:, :)
  ptr => obj%GetNodeCoordPointer()
  CALL OK(SIZE(ptr, 2) .EQ. 9_I4B, "GetNodeCoordPointer")
  CALL OK(ALL(ABS(ptr(1:2, 4) - 1.0_DFP) .LT. tol), &
          "GetNodeCoordPointer: node 4")
  ptr => NULL()
END BLOCK

CALL obj%DEALLOCATE()
CALL meshfile%DEALLOCATE()
END PROGRAM main
