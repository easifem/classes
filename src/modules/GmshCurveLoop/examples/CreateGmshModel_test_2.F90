!> author: Shion Shimizu
! date: 2026-12-22
! summary: Loops without a tag get different tags from Gmsh
!
! Needs easifemClasses built with USE_GMSH_SDK.
! A new loop has indx = 0. Two loops that get only their curves
! (SetCurveId) then get different tags from Gmsh, and both can bound
! a plane surface. The model is a unit square (lines 1 to 4) and a
! triangle (lines 5 to 7).

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Gmsh_Class, ONLY: Gmsh_
USE GmshCurveLoop_Class, ONLY: GmshCurveLoop_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(Gmsh_) :: gmsh
TYPE(GmshCurveLoop_) :: a, b
INTEGER(I4B) :: ierr
REAL(DFP), PARAMETER :: lc = 0.5_DFP

CALL e%SetQuietMode(math%yes)

ierr = gmsh%Initialize()
ierr = gmsh%option%SetNumber(name="General.Terminal", VALUE=0)
ierr = gmsh%model%add("CreateGmshModel_test_2")

! unit square
ierr = gmsh%model%geo%addPoint(x=0.0_DFP, y=0.0_DFP, z=0.0_DFP, &
                               meshSize=lc, tag=1)
ierr = gmsh%model%geo%addPoint(x=1.0_DFP, y=0.0_DFP, z=0.0_DFP, &
                               meshSize=lc, tag=2)
ierr = gmsh%model%geo%addPoint(x=1.0_DFP, y=1.0_DFP, z=0.0_DFP, &
                               meshSize=lc, tag=3)
ierr = gmsh%model%geo%addPoint(x=0.0_DFP, y=1.0_DFP, z=0.0_DFP, &
                               meshSize=lc, tag=4)
ierr = gmsh%model%geo%addLine(1, 2, 1)
ierr = gmsh%model%geo%addLine(2, 3, 2)
ierr = gmsh%model%geo%addLine(3, 4, 3)
ierr = gmsh%model%geo%addLine(4, 1, 4)

! triangle
ierr = gmsh%model%geo%addPoint(x=2.0_DFP, y=0.0_DFP, z=0.0_DFP, &
                               meshSize=lc, tag=5)
ierr = gmsh%model%geo%addPoint(x=3.0_DFP, y=0.0_DFP, z=0.0_DFP, &
                               meshSize=lc, tag=6)
ierr = gmsh%model%geo%addPoint(x=3.0_DFP, y=1.0_DFP, z=0.0_DFP, &
                               meshSize=lc, tag=7)
ierr = gmsh%model%geo%addLine(5, 6, 5)
ierr = gmsh%model%geo%addLine(6, 7, 6)
ierr = gmsh%model%geo%addLine(7, 5, 7)

! Test 1: a new loop asks Gmsh for the tag
BLOCK
  CALL OK(a%GetIndx() .EQ. 0, "a: default indx")
END BLOCK

CALL a%SetCurveId([1, 2, 3, 4])
CALL b%SetCurveId([5, 6, 7])
CALL a%CreateGmshModel(gmsh=gmsh)
CALL b%CreateGmshModel(gmsh=gmsh)

! Test 2: the loops get different tags
BLOCK
  CALL OK(a%GetIndx() .GT. 0, "a: tag from Gmsh")
  CALL OK(b%GetIndx() .GT. 0, "b: tag from Gmsh")
  CALL OK(a%GetIndx() .NE. b%GetIndx(), "a and b: different tags")
END BLOCK

! Test 3: each loop bounds its own surface
BLOCK
  INTEGER(I4B) :: sa, sb
  INTEGER(I4B), ALLOCATABLE :: dimTags(:, :)
  sa = gmsh%model%geo%addPlaneSurface([a%GetIndx()])
  sb = gmsh%model%geo%addPlaneSurface([b%GetIndx()])
  ierr = gmsh%model%geo%Synchronize()
  ierr = gmsh%model%GetEntities(dimTags=dimTags, dim=2)
  CALL OK(SIZE(dimTags, 2) .EQ. 2, "two surfaces in the model")
END BLOCK

ierr = gmsh%Finalize()
END PROGRAM main
