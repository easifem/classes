!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Add a plane surface to the Gmsh model
!
! CreateGmshModel adds the outer loop, the inner loops and then the
! plane surface to the built-in geometry of the Gmsh model. The curves
! of the loops must exist already. If the surface tag is 0, Gmsh
! chooses a tag and CreateGmshModel stores it in the surface.
!
! The test builds the unit square from the points 1 to 4 and the
! lines 1 to 4:
!
!   4 --- 3 --- 3
!   |           |
!   4           2
!   |           |
!   1 --- 1 --- 2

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

TYPE(Gmsh_) :: gmsh
TYPE(GmshCurveLoop_) :: outerloop
TYPE(GmshCurveLoopPointer_) :: innerloops(0)
INTEGER(I4B) :: ierr

CALL e%SetQuietMode(math%yes)

ierr = gmsh%Initialize()

! Test 1: a surface with tag 3
BLOCK
  TYPE(GmshPlaneSurface_) :: obj
  INTEGER(I4B), ALLOCATABLE :: dimTags(:, :)

  ierr = gmsh%model%Add("square1")
  CALL MakeSquare(gmsh)
  CALL outerloop%Initiate(curveId=[1, 2, 3, 4], indx=1_I4B, &
                          reorient=.FALSE.)
  CALL obj%Initiate(outerloop=outerloop, innerloops=innerloops, &
                    indx=3_I4B)
  CALL obj%CreateGmshModel(gmsh=gmsh)
  ierr = gmsh%model%geo%Synchronize()
  ierr = gmsh%model%GetEntities(dimTags=dimTags, DIM=2_I4B)
  CALL OK(SIZE(dimTags, 2) .EQ. 1_I4B, "one surface in the model")
  CALL OK(dimTags(2, 1) .EQ. 3_I4B, "surface tag is 3")
END BLOCK

! Test 2: tag 0, so Gmsh chooses the tag
BLOCK
  TYPE(GmshPlaneSurface_) :: obj
  INTEGER(I4B), ALLOCATABLE :: dimTags(:, :)

  ierr = gmsh%model%Add("square2")
  CALL MakeSquare(gmsh)
  CALL outerloop%Initiate(curveId=[1, 2, 3, 4], indx=1_I4B, &
                          reorient=.FALSE.)
  CALL obj%Initiate(outerloop=outerloop, innerloops=innerloops, &
                    indx=0_I4B)
  CALL obj%CreateGmshModel(gmsh=gmsh)
  CALL OK(obj%GetIndx() .GT. 0, "Gmsh tag is stored")
  ierr = gmsh%model%geo%Synchronize()
  ierr = gmsh%model%GetEntities(dimTags=dimTags, DIM=2_I4B)
  CALL OK(SIZE(dimTags, 2) .EQ. 1_I4B, "one surface in model 2")
  CALL OK(dimTags(2, 1) .EQ. obj%GetIndx(), "model tag equals GetIndx")
END BLOCK

ierr = gmsh%Finalize()

CONTAINS

! Points 1 to 4 and lines 1 to 4 of the unit square
SUBROUTINE MakeSquare(g)
  TYPE(Gmsh_), INTENT(INOUT) :: g

  REAL(DFP), PARAMETER :: h = 0.5_DFP, zero = 0.0_DFP, one = 1.0_DFP
  INTEGER(I4B) :: jerr

  jerr = g%model%geo%AddPoint(zero, zero, zero, h, 1_I4B)
  jerr = g%model%geo%AddPoint(one, zero, zero, h, 2_I4B)
  jerr = g%model%geo%AddPoint(one, one, zero, h, 3_I4B)
  jerr = g%model%geo%AddPoint(zero, one, zero, h, 4_I4B)
  jerr = g%model%geo%AddLine(1_I4B, 2_I4B, 1_I4B)
  jerr = g%model%geo%AddLine(2_I4B, 3_I4B, 2_I4B)
  jerr = g%model%geo%AddLine(3_I4B, 4_I4B, 3_I4B)
  jerr = g%model%geo%AddLine(4_I4B, 1_I4B, 4_I4B)
END SUBROUTINE MakeSquare

END PROGRAM main
