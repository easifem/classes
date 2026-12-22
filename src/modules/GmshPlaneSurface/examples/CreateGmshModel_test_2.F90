!> author: Shion Shimizu
! date: 2026-12-22
! summary: CreateGmshModel skips inner loops that are not set
!
! After AllocateInnerloops(tsize=1) the surface has one inner loop
! entry without a loop. CreateGmshModel passes only the tags of the
! loops that exist, so the surface is the full square. A surface that
! gets only its outer loop has the tag 0, and Gmsh picks its tag.
!
! The model has two unit squares: points 1 to 4 and lines 1 to 4, and
! points 5 to 8 and lines 5 to 8.
!
! Needs easifemClasses built with the Gmsh SDK (USE_GMSH_SDK).

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Gmsh_Class, ONLY: Gmsh_
USE GmshCurveLoop_Class, ONLY: GmshCurveLoop_
USE GmshCurveLoop_Class, ONLY: GmshCurveLoopPointer_
USE GmshPlaneSurface_Class, ONLY: GmshPlaneSurface_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: h = 0.5_DFP
TYPE(Gmsh_) :: gmsh
TYPE(GmshCurveLoop_) :: loop1, loop2
TYPE(GmshCurveLoopPointer_) :: innerloops(0)
TYPE(GmshPlaneSurface_) :: a, b
INTEGER(I4B) :: ierr

CALL e%SetQuietMode(math%yes)

ierr = gmsh%Initialize()
ierr = gmsh%option%SetNumber(name="General.Terminal", VALUE=0)
ierr = gmsh%model%Add("CreateGmshModel_test_2")

CALL MakeSquare(x0=0.0_DFP, first=1_I4B)
CALL MakeSquare(x0=2.0_DFP, first=5_I4B)

CALL loop1%Initiate(curveId=[1, 2, 3, 4], indx=1_I4B, reorient=.FALSE.)
CALL loop2%Initiate(curveId=[5, 6, 7, 8], indx=2_I4B, reorient=.FALSE.)

! surface a: tag 3, one inner loop entry without a loop
CALL a%Initiate(outerloop=loop1, innerloops=innerloops, indx=3_I4B)
CALL a%AllocateInnerloops(tsize=1_I4B)

! surface b: only the outer loop
CALL b%SetOuterloop(outerloop=loop2)

! Test 1: a new surface asks Gmsh for the tag
BLOCK
  CALL OK(b%GetIndx() .EQ. 0, "b: default indx")
END BLOCK

CALL a%CreateGmshModel(gmsh=gmsh)
CALL b%CreateGmshModel(gmsh=gmsh)
ierr = gmsh%model%geo%Synchronize()

! Test 2: both surfaces are in the model
BLOCK
  INTEGER(I4B), ALLOCATABLE :: dimTags(:, :)
  ierr = gmsh%model%GetEntities(dimTags=dimTags, dim=2)
  CALL OK(SIZE(dimTags, 2) .EQ. 2, "two surfaces in the model")
  CALL OK(b%GetIndx() .GT. 0, "b: tag from Gmsh")
  CALL OK(b%GetIndx() .NE. 3, "b: tag differs from a")
END BLOCK

! Test 3: surface a is bounded by the four lines of its outer loop only
BLOCK
  INTEGER(I4B), ALLOCATABLE :: outDimTags(:, :)
  INTEGER(I4B) :: dimTags(2, 1)
  dimTags(:, 1) = [2, 3]
  ierr = gmsh%model%GetBoundary(dimTags=dimTags, outDimTags=outDimTags, &
                                combined=.FALSE., oriented=.FALSE.)
  CALL OK(ierr .EQ. 0, "a: GetBoundary no error")
  CALL OK(SIZE(outDimTags, 2) .EQ. 4, "a: four boundary lines")
END BLOCK

ierr = gmsh%Finalize()

CONTAINS

! Points first to first+3 and lines first to first+3 of a unit square
SUBROUTINE MakeSquare(x0, first)
  REAL(DFP), INTENT(IN) :: x0
  INTEGER(I4B), INTENT(IN) :: first

  REAL(DFP), PARAMETER :: zero = 0.0_DFP, one = 1.0_DFP
  INTEGER(I4B) :: jerr, p

  p = first
  jerr = gmsh%model%geo%AddPoint(x0, zero, zero, h, p)
  jerr = gmsh%model%geo%AddPoint(x0 + one, zero, zero, h, p + 1)
  jerr = gmsh%model%geo%AddPoint(x0 + one, one, zero, h, p + 2)
  jerr = gmsh%model%geo%AddPoint(x0, one, zero, h, p + 3)
  jerr = gmsh%model%geo%AddLine(p, p + 1, p)
  jerr = gmsh%model%geo%AddLine(p + 1, p + 2, p + 1)
  jerr = gmsh%model%geo%AddLine(p + 2, p + 3, p + 2)
  jerr = gmsh%model%geo%AddLine(p + 3, p, p + 3)
END SUBROUTINE MakeSquare

END PROGRAM main
