!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Add the grid points of a 3 x 2 grid to a Gmsh model
!
! GeneratePoints adds one geo point for each column of allPoints, in
! node order. It does not synchronize the model; call
! gmsh%model%geo%Synchronize() before you query the model.
!
! Needs easifemClasses built with the Gmsh SDK (USE_GMSH_SDK).

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Gmsh_Class, ONLY: Gmsh_
USE GmshStructuredMesh2_Class, ONLY: GmshStructuredMesh2_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(GmshStructuredMesh2_) :: obj
TYPE(Gmsh_) :: gmsh
REAL(DFP) :: pointsOnAxis1(3, 3), pointsOnAxis2(3, 2)
INTEGER(I4B) :: ierr

CALL e%SetQuietMode(math%yes)

pointsOnAxis1 = 0.0_DFP
pointsOnAxis1(1, :) = [0.0_DFP, 1.0_DFP, 2.0_DFP]
pointsOnAxis2 = 0.0_DFP
pointsOnAxis2(2, :) = [0.0_DFP, 1.0_DFP]

CALL obj%Initiate(filename="GeneratePoints_test_1.msh", &
                  pointsOnAxis1=pointsOnAxis1, &
                  transfinitePointsOnAxis1=[3, 5], &
                  pointsOnAxis2=pointsOnAxis2, &
                  transfinitePointsOnAxis2=[4])

ierr = gmsh%Initialize()
ierr = gmsh%option%SetNumber(name="General.Terminal", VALUE=0)
ierr = gmsh%model%Add("GeneratePoints_test_1")

CALL obj%GeneratePoints(gmsh)
ierr = gmsh%model%geo%Synchronize()

! Test 1: the model has 6 points and no curves
BLOCK
  INTEGER(I4B), ALLOCATABLE :: dimTags(:, :)
  ierr = gmsh%model%GetEntities(dimTags=dimTags, dim=0)
  CALL OK(SIZE(dimTags, 2) .EQ. 6, "6 points")
  CALL OK(ALL(dimTags(2, :) .EQ. [1, 2, 3, 4, 5, 6]), "tags 1 to 6")
  ierr = gmsh%model%GetEntities(dimTags=dimTags, dim=1)
  CALL OK(SIZE(dimTags, 2) .EQ. 0, "no curves")
END BLOCK

ierr = gmsh%Finalize()
CALL obj%DEALLOCATE()
END PROGRAM main
