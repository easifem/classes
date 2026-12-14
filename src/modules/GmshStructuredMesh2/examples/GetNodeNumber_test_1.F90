!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Node number of grid point (i, j)
!
! The nodes are numbered along axis 1 first:
! node = (j - 1) * tPoints(1) + i. Column node of allPoints holds the
! coordinates of grid point (i, j).
!
!    4 ----- 5 ----- 6
!    |       |       |
!    1 ----- 2 ----- 3
!
! Needs easifemClasses built with the Gmsh SDK (USE_GMSH_SDK).

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GmshStructuredMesh2_Class, ONLY: GmshStructuredMesh2_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(GmshStructuredMesh2_) :: obj
REAL(DFP) :: pointsOnAxis1(3, 3), pointsOnAxis2(3, 2)

CALL e%SetQuietMode(math%yes)

pointsOnAxis1 = 0.0_DFP
pointsOnAxis1(1, :) = [0.0_DFP, 1.0_DFP, 2.0_DFP]
pointsOnAxis2 = 0.0_DFP
pointsOnAxis2(2, :) = [0.0_DFP, 1.0_DFP]

CALL obj%Initiate(filename="GetNodeNumber_test_1.msh", &
                  pointsOnAxis1=pointsOnAxis1, &
                  transfinitePointsOnAxis1=[2, 2], &
                  pointsOnAxis2=pointsOnAxis2, &
                  transfinitePointsOnAxis2=[2])

! Test 1: node numbers of the corners
BLOCK
  CALL OK(obj%GetNodeNumber(1, 1) .EQ. 1, "node (1,1) is 1")
  CALL OK(obj%GetNodeNumber(3, 1) .EQ. 3, "node (3,1) is 3")
  CALL OK(obj%GetNodeNumber(1, 2) .EQ. 4, "node (1,2) is 4")
  CALL OK(obj%GetNodeNumber(3, 2) .EQ. 6, "node (3,2) is 6")
END BLOCK

! Test 2: the node number points to the right coordinates
BLOCK
  INTEGER(I4B) :: node
  node = obj%GetNodeNumber(2, 2)
  CALL OK(node .EQ. 5, "node (2,2) is 5")
  CALL OK(ABS(obj%allPoints(1, node) - 1.0_DFP) .LT. tol .AND. &
          ABS(obj%allPoints(2, node) - 1.0_DFP) .LT. tol, &
          "node (2,2) is at (1, 1)")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
