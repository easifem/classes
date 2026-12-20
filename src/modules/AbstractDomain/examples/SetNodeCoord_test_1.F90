!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Set the node coordinates of the domain
!
! SetNodeCoord sets the coordinates of all meshes of the domain. With
! addContribution it adds scale * nodeCoord to them. nodeCoord has one
! column for each node of the surface mesh, like the array of GetNodeCoord.
!
! The mesh very_small_quad4_mesh.h5 is the unit square with nine nodes.
! The curve mesh has the nodes 1 to 8, the point mesh the nodes 1 to 4:
!
!   3 ---- 6 ---- 4
!   |      |      |
!   7 ---- 9 ---- 8
!   |      |      |
!   1 ---- 5 ---- 2

PROGRAM main
USE BaseType, ONLY: BoundingBox_
USE BaseType, ONLY: math => TypeMathOpt
USE BoundingBox_Method, ONLY: OPERATOR(.Xmax.)
USE BoundingBox_Method, ONLY: OPERATOR(.Xmin.)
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
REAL(DFP), ALLOCATABLE :: xij(:, :)

CALL e%SetQuietMode(EXCEPTION_INFORMATION, math%yes)

CALL meshfile%Initiate(filename=filename, mode="READ")
CALL meshfile%OPEN()
CALL obj%Initiate(hdf5=meshfile, group="")

CALL obj%GetNodeCoord(nodeCoord=xij)

! Test 1: add 2 * nodeCoord
BLOCK
  REAL(DFP) :: x(3)
  INTEGER(I4B) :: tsize
  CALL obj%SetNodeCoord(nodeCoord=xij, scale=2.0_DFP, &
                        addContribution=math%yes)
  CALL obj%GetNodeCoord(nodeCoord=x, tsize=tsize, globalNode=4_I4B)
  CALL OK(ALL(ABS(x(1:2) - 3.0_DFP) .LT. tol), "add")
END BLOCK

! Test 2: set nodeCoord
BLOCK
  REAL(DFP) :: x(3)
  INTEGER(I4B) :: tsize
  CALL obj%SetNodeCoord(nodeCoord=xij)
  CALL obj%GetNodeCoord(nodeCoord=x, tsize=tsize, globalNode=4_I4B)
  CALL OK(ALL(ABS(x(1:2) - 1.0_DFP) .LT. tol), "set")
END BLOCK

! Test 3: move all nodes by (10, 0); the meshes of lower dimension follow
BLOCK
  TYPE(BoundingBox_) :: box
  REAL(DFP) :: x(3)
  INTEGER(I4B) :: node, idim, tsize

  ! make the search trees for the old coordinates
  DO idim = 0, 2
    CALL obj%GetNearestNode(qv=[0.0_DFP, 0.0_DFP], x=x, globalNode=node, &
                            DIM=idim)
    CALL OK(node .EQ. 1_I4B, "before: nearest node of (0, 0)")
  END DO

  xij(1, :) = xij(1, :) + 10.0_DFP
  CALL obj%SetNodeCoord(nodeCoord=xij)

  DO idim = 0, 2
    CALL obj%GetNodeCoord(nodeCoord=x, tsize=tsize, globalNode=4_I4B, &
                          DIM=idim)
    CALL OK(ALL(ABS(x(1:2) - [11.0_DFP, 1.0_DFP]) .LT. tol), &
            "moved: node 4")
    CALL obj%GetNearestNode(qv=[11.0_DFP, 0.0_DFP], x=x, globalNode=node, &
                            DIM=idim)
    CALL OK(node .EQ. 2_I4B, "moved: nearest node of (11, 0)")
    CALL OK(ABS(x(1) - 11.0_DFP) .LT. tol, "moved: nearest coordinates")
    box = obj%GetBoundingBox(DIM=idim)
    CALL OK(ABS((.Xmin.box) - 10.0_DFP) .LT. tol, "moved: xmin")
    CALL OK(ABS((.Xmax.box) - 11.0_DFP) .LT. tol, "moved: xmax")
  END DO
END BLOCK

DEALLOCATE (xij)
CALL obj%DEALLOCATE()
CALL meshfile%DEALLOCATE()
END PROGRAM main
