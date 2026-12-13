!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Initiate with mesh types, coefficients and recombineAll
!
! meshTypeOnAxis1/2 and coeffOnAxis1/2 hold one value for each segment
! of the axis. The codes of the mesh types are in
! TypeGmshStructuredMesh2Opt (progression = 1, bump = 2). Every edge
! takes the values of the segment it lies on.
!
! A second call of Initiate replaces the old grid.
!
! Needs easifemClasses built with the Gmsh SDK (USE_GMSH_SDK).

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GmshStructuredMesh2_Class, ONLY: GmshStructuredMesh2_
USE GmshStructuredMesh2_Class, ONLY: TypeGmshStructuredMesh2Opt
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(GmshStructuredMesh2_) :: obj
REAL(DFP) :: pointsOnAxis1(3, 3), pointsOnAxis2(3, 2)
INTEGER(I4B) :: prog, bump

CALL e%SetQuietMode(math%yes)

prog = TypeGmshStructuredMesh2Opt%progression
bump = TypeGmshStructuredMesh2Opt%bump

pointsOnAxis1 = 0.0_DFP
pointsOnAxis1(1, :) = [0.0_DFP, 1.0_DFP, 2.0_DFP]
pointsOnAxis2 = 0.0_DFP
pointsOnAxis2(2, :) = [0.0_DFP, 1.0_DFP]

CALL obj%Initiate(filename="Initiate_test_2.msh", &
                  pointsOnAxis1=pointsOnAxis1, &
                  transfinitePointsOnAxis1=[3, 5], &
                  pointsOnAxis2=pointsOnAxis2, &
                  transfinitePointsOnAxis2=[4], &
                  recombineAll=math%no, &
                  meshTypeOnAxis1=[bump, prog], &
                  meshTypeOnAxis2=[bump], &
                  coeffOnAxis1=[0.5_DFP, 1.2_DFP], &
                  coeffOnAxis2=[2.0_DFP])

! Test 1: recombineAll is false
BLOCK
  CALL OK(.NOT. obj%recombineAll, "recombineAll is false")
END BLOCK

! Test 2: mesh type of each edge (edges 1-4 on axis 1, 5-7 on axis 2)
BLOCK
  CALL OK(obj%edge_meshType(1)%chars() .EQ. "Bump", "edge 1: Bump")
  CALL OK(obj%edge_meshType(2)%chars() .EQ. "Progression", &
          "edge 2: Progression")
  CALL OK(obj%edge_meshType(3)%chars() .EQ. "Bump", "edge 3: Bump")
  CALL OK(obj%edge_meshType(4)%chars() .EQ. "Progression", &
          "edge 4: Progression")
  CALL OK(obj%edge_meshType(5)%chars() .EQ. "Bump", "edge 5: Bump")
  CALL OK(obj%edge_meshType(7)%chars() .EQ. "Bump", "edge 7: Bump")
END BLOCK

! Test 3: coefficient of each edge
BLOCK
  REAL(DFP) :: expected(7)
  expected = [0.5_DFP, 1.2_DFP, 0.5_DFP, 1.2_DFP, &
              2.0_DFP, 2.0_DFP, 2.0_DFP]
  CALL OK(ALL(ABS(obj%edge_coeff - expected) .LT. tol), "edge_coeff")
END BLOCK

! Test 4: a second Initiate replaces the grid (2 x 2, defaults)
BLOCK
  REAL(DFP) :: p1(3, 2), p2(3, 2)
  p1 = 0.0_DFP
  p1(1, 2) = 4.0_DFP
  p2 = 0.0_DFP
  p2(2, 2) = 3.0_DFP
  CALL obj%Initiate(filename="square.msh", &
                    pointsOnAxis1=p1, transfinitePointsOnAxis1=[6], &
                    pointsOnAxis2=p2, transfinitePointsOnAxis2=[7])
  CALL OK(ALL(obj%tPoints .EQ. [2, 2]), "re-initiate: tPoints")
  CALL OK(obj%tEdges .EQ. 4, "re-initiate: tEdges")
  CALL OK(obj%tSurfaces .EQ. 1, "re-initiate: tSurfaces")
  CALL OK(obj%recombineAll, "re-initiate: recombineAll is true")
  CALL OK(ALL(obj%edge_tfp .EQ. [6, 6, 7, 7]), "re-initiate: edge_tfp")
  CALL OK(obj%edge_meshType(1)%chars() .EQ. "Progression", &
          "re-initiate: default mesh type")
  CALL OK(ABS(obj%allPoints(1, 4) - 4.0_DFP) .LT. tol .AND. &
          ABS(obj%allPoints(2, 4) - 3.0_DFP) .LT. tol, &
          "re-initiate: corner point (4, 3)")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
