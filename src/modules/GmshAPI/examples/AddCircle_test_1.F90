!> author: Shion Shimizu
! date: 2026-12-22
! summary: OpenCASCADE curves: AddCircle, AddCircleArc, AddEllipse, AddSpline
!
! The test adds four curves in the OpenCASCADE kernel, synchronizes the
! model and checks the bounding box of each curve.
!
! - AddCircle: a circle of radius 2 around (1, 1, 0).
! - AddCircleArc: the quarter arc from (1, 0, 0) to (0, 1, 0) around the
!   origin; the middle point is the center.
! - AddEllipse: an ellipse with radii 2 and 1 around (0, 0, 5).
! - AddSpline: a spline through (0, 0, 9), (1, 1, 9) and (2, 0, 9).
!
! The bounding boxes of OpenCASCADE are exact for lines, circles and
! planes, but can be larger for other shapes. CheckBox therefore checks
! that the box holds the exact box and is at most slack larger.
!
! The gmsh 5.0 C functions of these methods have more arguments than
! before (#1932).
!
! Needs easifemClasses built with the Gmsh SDK (USE_GMSH_SDK).

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE Gmsh_Class, ONLY: Gmsh_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(Gmsh_) :: gmsh
INTEGER(I4B) :: ierr, tCircle, tArc, tEllipse, tSpline, p1, p2, p3
INTEGER(I4B), ALLOCATABLE :: dimTags(:, :)

CALL e%SetQuietMode(math%yes)

ierr = gmsh%Initialize()
ierr = gmsh%option%SetNumber(name="General.Terminal", VALUE=0)
ierr = gmsh%model%Add("AddCircle_test")

tCircle = gmsh%model%occ%AddCircle(x=1.0_DFP, y=1.0_DFP, z=0.0_DFP, &
                                   r=2.0_DFP)

p1 = gmsh%model%occ%AddPoint(x=1.0_DFP, y=0.0_DFP, z=0.0_DFP, &
                             meshSize=0.1_DFP)
p2 = gmsh%model%occ%AddPoint(x=0.0_DFP, y=0.0_DFP, z=0.0_DFP, &
                             meshSize=0.1_DFP)
p3 = gmsh%model%occ%AddPoint(x=0.0_DFP, y=1.0_DFP, z=0.0_DFP, &
                             meshSize=0.1_DFP)
tArc = gmsh%model%occ%AddCircleArc(startTag=p1, centerTag=p2, endTag=p3)

tEllipse = gmsh%model%occ%AddEllipse(x=0.0_DFP, y=0.0_DFP, z=5.0_DFP, &
                                     r1=2.0_DFP, r2=1.0_DFP, &
                                     angle1=0.0_DFP, angle2=math%two_pi)

p1 = gmsh%model%occ%AddPoint(x=0.0_DFP, y=0.0_DFP, z=9.0_DFP, &
                             meshSize=0.1_DFP)
p2 = gmsh%model%occ%AddPoint(x=1.0_DFP, y=1.0_DFP, z=9.0_DFP, &
                             meshSize=0.1_DFP)
p3 = gmsh%model%occ%AddPoint(x=2.0_DFP, y=0.0_DFP, z=9.0_DFP, &
                             meshSize=0.1_DFP)
tSpline = gmsh%model%occ%AddSpline(pointTags=[p1, p2, p3])

ierr = gmsh%model%occ%Synchronize()

! Test 1: four curves
ierr = gmsh%model%GetEntities(dimTags=dimTags, dim=1)
CALL OK(SIZE(dimTags, 2) .EQ. 4, "four curves")
CALL OK(ALL([tCircle, tArc, tEllipse, tSpline] .GT. 0), "positive tags")

! Test 2: the bounding boxes
CALL CheckBox(tCircle, [-1.0_DFP, -1.0_DFP, 0.0_DFP, &
                        3.0_DFP, 3.0_DFP, 0.0_DFP], 0.0_DFP, "AddCircle")
CALL CheckBox(tArc, [0.0_DFP, 0.0_DFP, 0.0_DFP, &
                     1.0_DFP, 1.0_DFP, 0.0_DFP], 0.0_DFP, "AddCircleArc")
CALL CheckBox(tEllipse, [-2.0_DFP, -1.0_DFP, 5.0_DFP, &
                         2.0_DFP, 1.0_DFP, 5.0_DFP], 0.0_DFP, "AddEllipse")
CALL CheckBox(tSpline, [0.0_DFP, 0.0_DFP, 9.0_DFP, &
                        2.0_DFP, 1.0_DFP, 9.0_DFP], 0.4_DFP, "AddSpline")

ierr = gmsh%Finalize()

CONTAINS

! True if the bounding box of the curve tag holds box and is at most
! slack larger
SUBROUTINE CheckBox(tag, box, slack, msg)
  INTEGER(I4B), INTENT(IN) :: tag
  REAL(DFP), INTENT(IN) :: box(6), slack
  CHARACTER(*), INTENT(IN) :: msg
  REAL(DFP), PARAMETER :: tol = 1.0E-6_DFP
  REAL(DFP) :: b(6)
  LOGICAL(LGT) :: isok

  ierr = gmsh%model%GetBoundingBox(dim=1, tag=tag, xmin=b(1), ymin=b(2), &
                                   zmin=b(3), xmax=b(4), ymax=b(5), &
                                   zmax=b(6))
  isok = ALL(b(1:3) .LE. box(1:3) + tol) .AND. &
         ALL(b(4:6) .GE. box(4:6) - tol) .AND. &
         ALL(ABS(b - box) .LE. slack + tol)
  CALL OK(isok, msg//": bounding box")
END SUBROUTINE CheckBox

END PROGRAM main
