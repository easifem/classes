!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Number of the axis-2 edge that starts at grid point (i, j)
!
! The edges along axis 2 come after the tEdges1 edges along axis 1.
! The edge from point (i, j) to point (i, j + 1) has the number
! tEdges1 + (j - 1) * tPoints(1) + i.
!
!    4 ----- 5 ----- 6
!    |       |       |
!    5       6       7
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

TYPE(GmshStructuredMesh2_) :: obj
REAL(DFP) :: pointsOnAxis1(3, 3), pointsOnAxis2(3, 2)

CALL e%SetQuietMode(math%yes)

pointsOnAxis1 = 0.0_DFP
pointsOnAxis1(1, :) = [0.0_DFP, 1.0_DFP, 2.0_DFP]
pointsOnAxis2 = 0.0_DFP
pointsOnAxis2(2, :) = [0.0_DFP, 1.0_DFP]

CALL obj%Initiate(filename="GetEdgeNumberOnAxis2_test_1.msh", &
                  pointsOnAxis1=pointsOnAxis1, &
                  transfinitePointsOnAxis1=[2, 2], &
                  pointsOnAxis2=pointsOnAxis2, &
                  transfinitePointsOnAxis2=[2])

! Test 1: numbers of the three edges along axis 2
BLOCK
  CALL OK(obj%GetEdgeNumberOnAxis2(1, 1) .EQ. 5, "edge (1,1) is 5")
  CALL OK(obj%GetEdgeNumberOnAxis2(2, 1) .EQ. 6, "edge (2,1) is 6")
  CALL OK(obj%GetEdgeNumberOnAxis2(3, 1) .EQ. 7, "edge (3,1) is 7")
END BLOCK

! Test 2: the edge joins node (i, j) and node (i, j + 1)
BLOCK
  INTEGER(I4B) :: iedge
  iedge = obj%GetEdgeNumberOnAxis2(3, 1)
  CALL OK(obj%edges(1, iedge) .EQ. obj%GetNodeNumber(3, 1), &
          "edge (3,1) starts at node (3,1)")
  CALL OK(obj%edges(2, iedge) .EQ. obj%GetNodeNumber(3, 2), &
          "edge (3,1) ends at node (3,2)")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
