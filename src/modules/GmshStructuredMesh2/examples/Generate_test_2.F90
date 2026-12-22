!> author: Shion Shimizu
! date: 2026-12-22
! summary: Generate builds the grid in a model that has entities
!
! The model already has a triangle: 3 points, 3 lines, a curve loop
! and a surface. Generate then adds the 3 x 2 grid of Generate_test_1.
! The lines of the grid must join the points of the grid, and the
! surfaces must use the curves of the grid, whatever tags Gmsh gives
! them. So the model has 9 points, 10 curves and 3 surfaces; the grid
! surfaces cover x in [0, 1] and [1, 2]; the grid mesh has
! 2 * 3 + 4 * 3 = 18 quadrangles. The triangle is meshed with
! triangles only.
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

REAL(DFP), PARAMETER :: tol = 1.0E-6_DFP
TYPE(GmshStructuredMesh2_) :: obj
TYPE(Gmsh_) :: gmsh
REAL(DFP) :: pointsOnAxis1(3, 3), pointsOnAxis2(3, 2)
INTEGER(I4B) :: ierr, triangle

CALL e%SetQuietMode(math%yes)

pointsOnAxis1 = 0.0_DFP
pointsOnAxis1(1, :) = [0.0_DFP, 1.0_DFP, 2.0_DFP]
pointsOnAxis2 = 0.0_DFP
pointsOnAxis2(2, :) = [0.0_DFP, 1.0_DFP]

CALL obj%Initiate(filename="Generate_test_2.msh", &
                  pointsOnAxis1=pointsOnAxis1, &
                  transfinitePointsOnAxis1=[3, 5], &
                  pointsOnAxis2=pointsOnAxis2, &
                  transfinitePointsOnAxis2=[4])

ierr = gmsh%Initialize()
ierr = gmsh%option%SetNumber(name="General.Terminal", VALUE=0)
ierr = gmsh%model%Add("Generate_test_2")

! The triangle at x in [10, 11]
BLOCK
  INTEGER(I4B) :: p(3), c(3), loop
  p(1) = gmsh%model%geo%AddPoint(x=10.0_DFP, y=0.0_DFP, z=0.0_DFP, &
                                 meshSize=0.5_DFP)
  p(2) = gmsh%model%geo%AddPoint(x=11.0_DFP, y=0.0_DFP, z=0.0_DFP, &
                                 meshSize=0.5_DFP)
  p(3) = gmsh%model%geo%AddPoint(x=10.0_DFP, y=1.0_DFP, z=0.0_DFP, &
                                 meshSize=0.5_DFP)
  c(1) = gmsh%model%geo%AddLine(p(1), p(2))
  c(2) = gmsh%model%geo%AddLine(p(2), p(3))
  c(3) = gmsh%model%geo%AddLine(p(3), p(1))
  loop = gmsh%model%geo%AddCurveLoop(curveTags=c)
  triangle = gmsh%model%geo%AddPlaneSurface(wireTags=[loop])
END BLOCK

CALL obj%Generate(gmsh)

! Test 1: the model has 9 points, 10 curves and 3 surfaces
BLOCK
  INTEGER(I4B), ALLOCATABLE :: dimTags(:, :)
  ierr = gmsh%model%GetEntities(dimTags=dimTags, dim=0)
  CALL OK(SIZE(dimTags, 2) .EQ. 9, "9 points")
  ierr = gmsh%model%GetEntities(dimTags=dimTags, dim=1)
  CALL OK(SIZE(dimTags, 2) .EQ. 10, "10 curves")
  ierr = gmsh%model%GetEntities(dimTags=dimTags, dim=2)
  CALL OK(SIZE(dimTags, 2) .EQ. 3, "3 surfaces")
END BLOCK

! Test 2: the grid surfaces cover x in [0, 1] and [1, 2], y in [0, 1]
BLOCK
  INTEGER(I4B), ALLOCATABLE :: dimTags(:, :), gridTags(:)
  REAL(DFP) :: xmin, ymin, zmin, xmax, ymax, zmax
  REAL(DFP), PARAMETER :: x0(2) = [0.0_DFP, 1.0_DFP]
  INTEGER(I4B) :: ii
  LOGICAL :: isok

  ierr = gmsh%model%GetEntities(dimTags=dimTags, dim=2)
  gridTags = PACK(dimTags(2, :), dimTags(2, :) .NE. triangle)
  isok = SIZE(gridTags) .EQ. 2
  IF (isok) THEN
    DO ii = 1, 2
      ierr = gmsh%model%GetBoundingBox(dim=2, tag=gridTags(ii), &
                                       xmin=xmin, ymin=ymin, zmin=zmin, &
                                       xmax=xmax, ymax=ymax, zmax=zmax)
      isok = isok .AND. ABS(xmin - x0(ii)) .LT. tol &
             .AND. ABS(xmax - x0(ii) - 1.0_DFP) .LT. tol &
             .AND. ABS(ymin) .LT. tol .AND. ABS(ymax - 1.0_DFP) .LT. tol
    END DO
  END IF
  CALL OK(isok, "bounding boxes of the grid surfaces")
END BLOCK

! Test 3: the grid mesh has 18 quadrangles
BLOCK
  REAL(DFP) :: val
  ierr = gmsh%option%GetNumber(name="Mesh.NbQuadrangles", VALUE=val)
  CALL OK(NINT(val) .EQ. 18, "18 quadrangles")
END BLOCK

ierr = gmsh%Finalize()
CALL obj%DEALLOCATE()
END PROGRAM main
