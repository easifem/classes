!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Initiate a 3 x 2 structured grid with the default options
!
! Axis 1 has the points x = 0, 1, 2 and axis 2 has y = 0, 1. Point
! (i, j) of the grid is pointsOnAxis1(:, i) + pointsOnAxis2(:, j).
! The grid has 6 nodes, 4 edges along axis 1, 3 edges along axis 2
! and 2 surfaces.
!
!    4 --3-- 5 --4-- 6
!    |       |       |
!    5   S1  6   S2  7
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

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(GmshStructuredMesh2_) :: obj
REAL(DFP) :: pointsOnAxis1(3, 3), pointsOnAxis2(3, 2)

CALL e%SetQuietMode(math%yes)

pointsOnAxis1 = 0.0_DFP
pointsOnAxis1(1, :) = [0.0_DFP, 1.0_DFP, 2.0_DFP]
pointsOnAxis2 = 0.0_DFP
pointsOnAxis2(2, :) = [0.0_DFP, 1.0_DFP]

CALL obj%Initiate(filename="Initiate_test_1.msh", &
                  pointsOnAxis1=pointsOnAxis1, &
                  transfinitePointsOnAxis1=[3, 5], &
                  pointsOnAxis2=pointsOnAxis2, &
                  transfinitePointsOnAxis2=[4])

! Test 1: counts of points, edges and surfaces
BLOCK
  CALL OK(ALL(obj%tPoints .EQ. [3, 2]), "tPoints")
  CALL OK(obj%tEdges1 .EQ. 4, "tEdges1")
  CALL OK(obj%tEdges2 .EQ. 3, "tEdges2")
  CALL OK(obj%tEdges .EQ. 7, "tEdges")
  CALL OK(obj%tSurfaces .EQ. 2, "tSurfaces")
END BLOCK

! Test 2: filename and default recombineAll
BLOCK
  CALL OK(obj%filename%chars() .EQ. "Initiate_test_1.msh", "filename")
  CALL OK(obj%recombineAll, "recombineAll default is true")
END BLOCK

! Test 3: coordinates of all points, z is zero
BLOCK
  REAL(DFP) :: expected(3, 6)
  expected(1, :) = [0.0_DFP, 1.0_DFP, 2.0_DFP, 0.0_DFP, 1.0_DFP, 2.0_DFP]
  expected(2, :) = [0.0_DFP, 0.0_DFP, 0.0_DFP, 1.0_DFP, 1.0_DFP, 1.0_DFP]
  expected(3, :) = 0.0_DFP
  CALL OK(ALL(SHAPE(obj%allPoints) .EQ. [3, 6]), "shape of allPoints")
  CALL OK(ALL(ABS(obj%allPoints - expected) .LT. tol), "allPoints")
END BLOCK

! Test 4: end points of the edges
BLOCK
  INTEGER(I4B) :: expected(2, 7)
  expected = RESHAPE([1, 2, 2, 3, 4, 5, 5, 6, 1, 4, 2, 5, 3, 6], [2, 7])
  CALL OK(ALL(obj%edges .EQ. expected), "edges")
END BLOCK

! Test 5: curve loops of the two surfaces
BLOCK
  CALL OK(ALL(obj%curveLoops(:, 1) .EQ. [1, 6, -3, -5]), "curveLoop 1")
  CALL OK(ALL(obj%curveLoops(:, 2) .EQ. [2, 7, -4, -6]), "curveLoop 2")
END BLOCK

! Test 6: transfinite points, default mesh type and coefficient
BLOCK
  INTEGER(I4B) :: ii
  LOGICAL :: isok
  CALL OK(ALL(obj%edge_tfp .EQ. [3, 5, 3, 5, 4, 4, 4]), "edge_tfp")
  isok = .TRUE.
  DO ii = 1, obj%tEdges
    isok = isok .AND. (obj%edge_meshType(ii)%chars() .EQ. "Progression")
  END DO
  CALL OK(isok, "edge_meshType default is Progression")
  CALL OK(ALL(ABS(obj%edge_coeff - 1.0_DFP) .LT. tol), &
          "edge_coeff default is 1")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
