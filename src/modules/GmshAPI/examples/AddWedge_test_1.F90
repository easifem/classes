!> author: Shion Shimizu
! date: 2026-12-22
! summary: OpenCASCADE volumes: AddWedge, AddTorus and AddThruSections
!
! The test adds three volumes in the OpenCASCADE kernel, synchronizes the
! model and checks the bounding box of each volume.
!
! - AddWedge: a wedge at the origin with extents 1, 2 and 3.
! - AddTorus: a torus around (10, 0, 0) with radii 2 and 0.5.
! - AddThruSections: the volume through two circles of radius 1 around
!   (20, 0, 20) and (20, 0, 22), a cylinder.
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
INTEGER(I4B) :: ierr, tWedge, tTorus, c1, c2, w1, w2
INTEGER(I4B), ALLOCATABLE :: dimTags(:, :), outDimTags(:)

CALL e%SetQuietMode(math%yes)

ierr = gmsh%Initialize()
ierr = gmsh%option%SetNumber(name="General.Terminal", VALUE=0)
ierr = gmsh%model%Add("AddWedge_test")

tWedge = gmsh%model%occ%AddWedge(x=0.0_DFP, y=0.0_DFP, z=0.0_DFP, &
                                 dx=1.0_DFP, dy=2.0_DFP, dz=3.0_DFP)

tTorus = gmsh%model%occ%AddTorus(x=10.0_DFP, y=0.0_DFP, z=0.0_DFP, &
                                 r1=2.0_DFP, r2=0.5_DFP)

c1 = gmsh%model%occ%AddCircle(x=20.0_DFP, y=0.0_DFP, z=20.0_DFP, &
                              r=1.0_DFP)
c2 = gmsh%model%occ%AddCircle(x=20.0_DFP, y=0.0_DFP, z=22.0_DFP, &
                              r=1.0_DFP)
w1 = gmsh%model%occ%AddWire(curveTags=[c1])
w2 = gmsh%model%occ%AddWire(curveTags=[c2])
ierr = gmsh%model%occ%AddThruSections(wireTags=[w1, w2], &
                                      outDimTags=outDimTags)

ierr = gmsh%model%occ%Synchronize()

! Test 1: three volumes
ierr = gmsh%model%GetEntities(dimTags=dimTags, dim=3)
CALL OK(SIZE(dimTags, 2) .EQ. 3, "three volumes")
CALL OK(ALL([tWedge, tTorus] .GT. 0), "positive tags")

! Test 2: AddThruSections returns one volume as (dim, tag)
CALL OK(SIZE(outDimTags) .EQ. 2, "AddThruSections: one entity")
CALL OK(outDimTags(1) .EQ. 3, "AddThruSections: a volume")

! Test 3: the bounding boxes
CALL CheckBox(tWedge, [0.0_DFP, 0.0_DFP, 0.0_DFP, &
                       1.0_DFP, 2.0_DFP, 3.0_DFP], 0.0_DFP, "AddWedge")
CALL CheckBox(tTorus, [7.5_DFP, -2.5_DFP, -0.5_DFP, &
                       12.5_DFP, 2.5_DFP, 0.5_DFP], 0.3_DFP, "AddTorus")
CALL CheckBox(outDimTags(2), [19.0_DFP, -1.0_DFP, 20.0_DFP, &
                              21.0_DFP, 1.0_DFP, 22.0_DFP], 0.0_DFP, &
              "AddThruSections")

ierr = gmsh%Finalize()

CONTAINS

! True if the bounding box of the volume tag holds box and is at most
! slack larger
SUBROUTINE CheckBox(tag, box, slack, msg)
  INTEGER(I4B), INTENT(IN) :: tag
  REAL(DFP), INTENT(IN) :: box(6), slack
  CHARACTER(*), INTENT(IN) :: msg
  REAL(DFP), PARAMETER :: tol = 1.0E-6_DFP
  REAL(DFP) :: b(6)
  LOGICAL(LGT) :: isok

  ierr = gmsh%model%GetBoundingBox(dim=3, tag=tag, xmin=b(1), ymin=b(2), &
                                   zmin=b(3), xmax=b(4), ymax=b(5), &
                                   zmax=b(6))
  isok = ALL(b(1:3) .LE. box(1:3) + tol) .AND. &
         ALL(b(4:6) .GE. box(4:6) - tol) .AND. &
         ALL(ABS(b - box) .LE. slack + tol)
  CALL OK(isok, msg//": bounding box")
END SUBROUTINE CheckBox

END PROGRAM main
