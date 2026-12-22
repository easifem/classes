!> author: Shion Shimizu
! date: 2026-12-22
! summary: OpenCASCADE surfaces: AddDisk and AddSurfaceFilling
!
! The test adds two surfaces in the OpenCASCADE kernel, synchronizes the
! model and checks the bounding box of each surface.
!
! - AddDisk: a disk with radii 2 and 1 around the origin.
! - AddSurfaceFilling: the surface that fills a circle of radius 1
!   around (5, 0, 0), without extra points.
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
INTEGER(I4B) :: ierr, tDisk, tFill, tCircle, tWire
INTEGER(I4B), ALLOCATABLE :: dimTags(:, :)

CALL e%SetQuietMode(math%yes)

ierr = gmsh%Initialize()
ierr = gmsh%option%SetNumber(name="General.Terminal", VALUE=0)
ierr = gmsh%model%Add("AddDisk_test")

tDisk = gmsh%model%occ%AddDisk(xc=0.0_DFP, yc=0.0_DFP, zc=0.0_DFP, &
                               rx=2.0_DFP, ry=1.0_DFP)

tCircle = gmsh%model%occ%AddCircle(x=5.0_DFP, y=0.0_DFP, z=0.0_DFP, &
                                   r=1.0_DFP)
tWire = gmsh%model%occ%AddWire(curveTags=[tCircle])
tFill = gmsh%model%occ%AddSurfaceFilling(wireTag=tWire, &
                                         pointTags=[INTEGER(I4B) ::])

ierr = gmsh%model%occ%Synchronize()

! Test 1: two surfaces
ierr = gmsh%model%GetEntities(dimTags=dimTags, dim=2)
CALL OK(SIZE(dimTags, 2) .EQ. 2, "two surfaces")
CALL OK(ALL([tDisk, tFill] .GT. 0), "positive tags")

! Test 2: the bounding boxes
CALL CheckBox(tDisk, [-2.0_DFP, -1.0_DFP, 0.0_DFP, &
                      2.0_DFP, 1.0_DFP, 0.0_DFP], 0.0_DFP, "AddDisk")
CALL CheckBox(tFill, [4.0_DFP, -1.0_DFP, 0.0_DFP, &
                      6.0_DFP, 1.0_DFP, 0.0_DFP], 0.5_DFP, &
              "AddSurfaceFilling")

ierr = gmsh%Finalize()

CONTAINS

! True if the bounding box of the surface tag holds box and is at most
! slack larger
SUBROUTINE CheckBox(tag, box, slack, msg)
  INTEGER(I4B), INTENT(IN) :: tag
  REAL(DFP), INTENT(IN) :: box(6), slack
  CHARACTER(*), INTENT(IN) :: msg
  REAL(DFP), PARAMETER :: tol = 1.0E-6_DFP
  REAL(DFP) :: b(6)
  LOGICAL(LGT) :: isok

  ierr = gmsh%model%GetBoundingBox(dim=2, tag=tag, xmin=b(1), ymin=b(2), &
                                   zmin=b(3), xmax=b(4), ymax=b(5), &
                                   zmax=b(6))
  isok = ALL(b(1:3) .LE. box(1:3) + tol) .AND. &
         ALL(b(4:6) .GE. box(4:6) - tol) .AND. &
         ALL(ABS(b - box) .LE. slack + tol)
  CALL OK(isok, msg//": bounding box")
END SUBROUTINE CheckBox

END PROGRAM main
