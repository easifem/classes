!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Number of the axis-1 edge that starts at grid point (i, j)
!
! The edges along axis 1 come first. The edge from point (i, j) to
! point (i + 1, j) has the number (j - 1) * (tPoints(1) - 1) + i.
!
!    4 --3-- 5 --4-- 6
!    |       |       |
!    1 --1-- 2 --2-- 3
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

CALL obj%Initiate(filename="GetEdgeNumberOnAxis1_test_1.msh", &
                  pointsOnAxis1=pointsOnAxis1, &
                  transfinitePointsOnAxis1=[2, 2], &
                  pointsOnAxis2=pointsOnAxis2, &
                  transfinitePointsOnAxis2=[2])

! Test 1: numbers of the four edges along axis 1
BLOCK
  CALL OK(obj%GetEdgeNumberOnAxis1(1, 1) .EQ. 1, "edge (1,1) is 1")
  CALL OK(obj%GetEdgeNumberOnAxis1(2, 1) .EQ. 2, "edge (2,1) is 2")
  CALL OK(obj%GetEdgeNumberOnAxis1(1, 2) .EQ. 3, "edge (1,2) is 3")
  CALL OK(obj%GetEdgeNumberOnAxis1(2, 2) .EQ. 4, "edge (2,2) is 4")
END BLOCK

! Test 2: the edge joins node (i, j) and node (i + 1, j)
BLOCK
  INTEGER(I4B) :: iedge
  iedge = obj%GetEdgeNumberOnAxis1(2, 2)
  CALL OK(obj%edges(1, iedge) .EQ. obj%GetNodeNumber(2, 2), &
          "edge (2,2) starts at node (2,2)")
  CALL OK(obj%edges(2, iedge) .EQ. obj%GetNodeNumber(3, 2), &
          "edge (2,2) ends at node (3,2)")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
