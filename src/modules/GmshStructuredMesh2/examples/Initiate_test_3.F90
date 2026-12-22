!> author: Shion Shimizu
! date: 2026-12-22
! summary: Initiate keeps the z-coordinates of the points
!
! Point (i, j) of the grid is pointsOnAxis1(:, i) + pointsOnAxis2(:, j)
! for all three coordinates. Axis 1 has z = 1 and axis 2 has
! z = 0 and 0.5, so the first row of the grid is at z = 1 and the
! second row at z = 1.5: the grid lies on a tilted plane.
! GeneratePoints adds the points with these z-coordinates.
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

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(GmshStructuredMesh2_) :: obj
TYPE(Gmsh_) :: gmsh
REAL(DFP) :: pointsOnAxis1(3, 3), pointsOnAxis2(3, 2)
INTEGER(I4B) :: ierr

CALL e%SetQuietMode(math%yes)

pointsOnAxis1 = 0.0_DFP
pointsOnAxis1(1, :) = [0.0_DFP, 1.0_DFP, 2.0_DFP]
pointsOnAxis1(3, :) = 1.0_DFP
pointsOnAxis2 = 0.0_DFP
pointsOnAxis2(2, :) = [0.0_DFP, 1.0_DFP]
pointsOnAxis2(3, :) = [0.0_DFP, 0.5_DFP]

CALL obj%Initiate(filename="Initiate_test_3.msh", &
                  pointsOnAxis1=pointsOnAxis1, &
                  transfinitePointsOnAxis1=[3, 5], &
                  pointsOnAxis2=pointsOnAxis2, &
                  transfinitePointsOnAxis2=[4])

! Test 1: coordinates of all points, z included
BLOCK
  REAL(DFP) :: expected(3, 6)
  expected(1, :) = [0.0_DFP, 1.0_DFP, 2.0_DFP, 0.0_DFP, 1.0_DFP, 2.0_DFP]
  expected(2, :) = [0.0_DFP, 0.0_DFP, 0.0_DFP, 1.0_DFP, 1.0_DFP, 1.0_DFP]
  expected(3, :) = [1.0_DFP, 1.0_DFP, 1.0_DFP, 1.5_DFP, 1.5_DFP, 1.5_DFP]
  CALL OK(ALL(ABS(obj%allPoints(1:2, :) - expected(1:2, :)) .LT. tol), &
          "x and y of allPoints")
  CALL OK(ALL(ABS(obj%allPoints(3, :) - expected(3, :)) .LT. tol), &
          "z of allPoints")
END BLOCK

ierr = gmsh%Initialize()
ierr = gmsh%option%SetNumber(name="General.Terminal", VALUE=0)
ierr = gmsh%model%Add("Initiate_test_3")

CALL obj%GeneratePoints(gmsh)
ierr = gmsh%model%geo%Synchronize()

! Test 2: the Gmsh points lie between z = 1 and z = 1.5
BLOCK
  REAL(DFP) :: xmin, ymin, zmin, xmax, ymax, zmax
  ierr = gmsh%model%GetBoundingBox(dim=-1, tag=-1, &
                                   xmin=xmin, ymin=ymin, zmin=zmin, &
                                   xmax=xmax, ymax=ymax, zmax=zmax)
  CALL OK(ABS(zmin - 1.0_DFP) .LT. 1.0E-6_DFP, "Gmsh zmin is 1")
  CALL OK(ABS(zmax - 1.5_DFP) .LT. 1.0E-6_DFP, "Gmsh zmax is 1.5")
END BLOCK

ierr = gmsh%Finalize()
CALL obj%DEALLOCATE()
END PROGRAM main
