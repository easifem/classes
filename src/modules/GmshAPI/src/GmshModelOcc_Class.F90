! This program is a part of EASIFEM library
! Copyright (C) 2020-2021  Vikas Sharma, Ph.D
!
! This program is free software: you can redistribute it and/or modify
! it under the terms of the GNU General Public License as published by
! the Free Software Foundation, either version 3 of the License, or
! (at your option) any later version.
!
! This program is distributed in the hope that it will be useful,
! but WITHOUT ANY WARRANTY; without even the implied warranty of
! MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
! GNU General Public License for more details.
!
! You should have received a copy of the GNU General Public License
! along with this program.  If not, see <https: //www.gnu.org/licenses/>
!

MODULE GmshModelOcc_Class
USE GlobalData, ONLY: DFP, I4B, LGT
USE GmshModelOccMesh_Class, ONLY: GmshModelOccMesh_
IMPLICIT NONE

PRIVATE
PUBLIC :: GmshModelOcc_
PUBLIC :: TypeGmshModelOcc
PUBLIC :: GmshModelOccPointer_

!----------------------------------------------------------------------------
!                                                              GmshModelOcc_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-17
! summary: GmshModel Occ model

TYPE :: GmshModelOcc_
  PRIVATE
  TYPE(GmshModelOccMesh_), PUBLIC, POINTER :: mesh => NULL()

CONTAINS
  PRIVATE
  PROCEDURE, PUBLIC, PASS(obj) :: Initiate => obj_Initiate
  PROCEDURE, PUBLIC, PASS(obj) :: AddPoint => obj_AddPoint
  PROCEDURE, PUBLIC, PASS(obj) :: AddLine => obj_AddLine
  PROCEDURE, PUBLIC, PASS(obj) :: AddCircleArc => obj_AddCircleArc
  PROCEDURE, PUBLIC, PASS(obj) :: AddCircle => obj_AddCircle
  PROCEDURE, PUBLIC, PASS(obj) :: AddEllipseArc => obj_AddEllipseArc
  PROCEDURE, PUBLIC, PASS(obj) :: AddEllipse => obj_AddEllipse
  PROCEDURE, PUBLIC, PASS(obj) :: AddSpline => obj_AddSpline
  PROCEDURE, PUBLIC, PASS(obj) :: AddBSpline => obj_AddBSpline
  PROCEDURE, PUBLIC, PASS(obj) :: AddBezier => obj_AddBezier
  PROCEDURE, PUBLIC, PASS(obj) :: AddWire => obj_AddWire
  PROCEDURE, PUBLIC, PASS(obj) :: AddCurveLoop => obj_AddCurveLoop
  PROCEDURE, PUBLIC, PASS(obj) :: AddRectangle => obj_AddRectangle
  PROCEDURE, PUBLIC, PASS(obj) :: AddDisk => obj_AddDisk
  PROCEDURE, PUBLIC, PASS(obj) :: AddPlaneSurface => obj_AddPlaneSurface
  PROCEDURE, PUBLIC, PASS(obj) :: AddSurfaceFilling => obj_AddSurfaceFilling
  PROCEDURE, PUBLIC, PASS(obj) :: AddBSplineFilling => obj_AddBSplineFilling
  PROCEDURE, PUBLIC, PASS(obj) :: AddBezierFilling => obj_AddBezierFilling
  PROCEDURE, PUBLIC, PASS(obj) :: AddBSplineSurface => obj_AddBSplineSurface
  PROCEDURE, PUBLIC, PASS(obj) :: AddTrimmedSurface => obj_AddTrimmedSurface
  PROCEDURE, PUBLIC, PASS(obj) :: AddSurfaceLoop => obj_AddSurfaceLoop
  PROCEDURE, PUBLIC, PASS(obj) :: AddVolume => obj_AddVolume
  PROCEDURE, PUBLIC, PASS(obj) :: AddSphere => obj_AddSphere
  PROCEDURE, PUBLIC, PASS(obj) :: AddBox => obj_AddBox
  PROCEDURE, PUBLIC, PASS(obj) :: AddCylinder => obj_AddCylinder
  PROCEDURE, PUBLIC, PASS(obj) :: AddCone => obj_AddCone
  PROCEDURE, PUBLIC, PASS(obj) :: AddWedge => obj_AddWedge
  PROCEDURE, PUBLIC, PASS(obj) :: AddTorus => obj_AddTorus
  PROCEDURE, PUBLIC, PASS(obj) :: AddThruSections => obj_AddThruSections
  PROCEDURE, PUBLIC, PASS(obj) :: Synchronize => obj_Synchronize
END TYPE GmshModelOcc_

!----------------------------------------------------------------------------
!                                                           TypeGmshModelOcc
!----------------------------------------------------------------------------

TYPE(GmshModelOcc_), PARAMETER :: TypeGmshModelOcc = GmshModelOcc_()

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

TYPE :: GmshModelOccPointer_
  CLASS(GmshModelOcc_), POINTER :: Ptr => NULL()
END TYPE GmshModelOccPointer_

!----------------------------------------------------------------------------
!                                                                  Initiate
!----------------------------------------------------------------------------

INTERFACE
  MODULE SUBROUTINE obj_Initiate(obj)
    CLASS(GmshModelOcc_), INTENT(INOUT) :: obj
  END SUBROUTINE obj_Initiate
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

INTERFACE
  MODULE FUNCTION obj_AddPoint(obj, x, y, z, meshSize, tag) RESULT(ans)
    CLASS(GmshModelOcc_), INTENT(INOUT) :: obj
    REAL(DFP), INTENT(IN) :: x, y, z, meshSize
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: tag
    INTEGER(I4B) :: ans
  END FUNCTION obj_AddPoint
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

INTERFACE
  MODULE FUNCTION obj_AddLine(obj, startTag, endTag, tag) RESULT(ans)
    CLASS(GmshModelOcc_), INTENT(INOUT) :: obj
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: tag
    INTEGER(I4B), INTENT(IN) :: startTag, endTag
    INTEGER(I4B) :: ans
  END FUNCTION obj_AddLine
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-18
! summary: Add a circle arc in the OpenCASCADE CAD representation
!
! Adds the circle arc from the point `startTag` to the point `endTag`,
! with center at the point `centerTag`.
!
! Changes:
!   - 2026-12-22: the C binding follows the gmsh 5.0 API and passes
!     `centerTag` as the center. Before, gmsh read wrong arguments and
!     crashed (#1932).
!
! Returns: the tag of the circle arc.
!
! Examples
!
! - [test 1](|classes|GmshAPI/examples/AddCircle_test_1.F90)
!
! See also: [[GmshModelOcc_:AddCircle]]

INTERFACE
  MODULE FUNCTION obj_AddCircleArc(obj, startTag, centerTag, endTag, tag) &
    RESULT(ans)
    CLASS(GmshModelOcc_), INTENT(INOUT) :: obj
    !! OpenCASCADE kernel of the model
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: tag
    !! tag of the arc; if absent, Gmsh selects a new tag
    INTEGER(I4B), INTENT(IN) :: startTag, centerTag, endTag
    !! tags of the start point, the center point and the end point
    INTEGER(I4B) :: ans
  END FUNCTION obj_AddCircleArc
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-18
! summary: Add a circle in the OpenCASCADE CAD representation
!
! Adds the circle with center (`x`, `y`, `z`) and radius `r` in the plane
! normal to the z-axis. If `angle1` and `angle2` are given, it adds the
! circle arc between the two angles (radians); the defaults are 0 and
! 2 pi.
!
! Changes:
!   - 2026-12-22: the C binding follows the gmsh 5.0 API; no `zAxis` and
!     no `xAxis` are given. Before, gmsh read wrong arguments and crashed
!     (#1932).
!
! Returns: the tag of the circle.
!
! Examples
!
! - [test 1](|classes|GmshAPI/examples/AddCircle_test_1.F90)
!
! See also: [[GmshModelOcc_:AddCircleArc]], [[GmshModelOcc_:AddDisk]]

INTERFACE
  MODULE FUNCTION obj_AddCircle(obj, x, y, z, r, tag, angle1, angle2) &
    RESULT(ans)
    CLASS(GmshModelOcc_), INTENT(INOUT) :: obj
    !! OpenCASCADE kernel of the model
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: tag
    !! tag of the circle; if absent, Gmsh selects a new tag
    REAL(DFP), INTENT(IN) :: x, y, z, r
    !! center and radius
    REAL(DFP), OPTIONAL, INTENT(IN) :: angle1, angle2
    !! start and end angles of the arc (radians); default 0 and 2 pi
    INTEGER(I4B) :: ans
  END FUNCTION obj_AddCircle
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

INTERFACE
  MODULE FUNCTION obj_AddEllipseArc( &
    obj, startTag, centerTag, majorTag, endTag, tag) RESULT(ans)
    CLASS(GmshModelOcc_), INTENT(INOUT) :: obj
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: tag
    INTEGER(I4B), INTENT(IN) :: startTag, centerTag, majorTag, endTag
    INTEGER(I4B) :: ans
  END FUNCTION obj_AddEllipseArc
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-18
! summary: Add an ellipse in the OpenCASCADE CAD representation
!
! Adds the ellipse arc with center (`x`, `y`, `z`), radius `r1` along the
! x-axis and radius `r2` along the y-axis, between the angles `angle1`
! and `angle2` (radians). OpenCASCADE needs `r1` >= `r2`.
!
! Changes:
!   - 2026-12-22: the C binding follows the gmsh 5.0 API; no `zAxis` and
!     no `xAxis` are given. Before, gmsh read wrong arguments and crashed
!     (#1932).
!
! Returns: the tag of the ellipse.
!
! Examples
!
! - [test 1](|classes|GmshAPI/examples/AddCircle_test_1.F90)
!
! See also: [[GmshModelOcc_:AddCircle]]

INTERFACE
  MODULE FUNCTION obj_AddEllipse(obj, x, y, z, r1, r2, tag, angle1, angle2) &
    RESULT(ans)
    CLASS(GmshModelOcc_), INTENT(INOUT) :: obj
    !! OpenCASCADE kernel of the model
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: tag
    !! tag of the ellipse; if absent, Gmsh selects a new tag
    REAL(DFP), INTENT(IN) :: x, y, z, r1, r2, angle1, angle2
    !! center, radii along x and y, start and end angles (radians)
    INTEGER(I4B) :: ans
  END FUNCTION obj_AddEllipse
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-18
! summary: Add a spline in the OpenCASCADE CAD representation
!
! Adds the spline (C2 b-spline) curve through the points `pointTags`. If
! the first and the last points are the same, the curve is periodic.
!
! Changes:
!   - 2026-12-22: the C binding follows the gmsh 5.0 API; no tangents are
!     given. Before, gmsh read wrong arguments and crashed (#1932).
!
! Returns: the tag of the spline.
!
! Examples
!
! - [test 1](|classes|GmshAPI/examples/AddCircle_test_1.F90)


INTERFACE
  MODULE FUNCTION obj_AddSpline(obj, pointTags, tag) RESULT(ans)
    CLASS(GmshModelOcc_), INTENT(INOUT) :: obj
    !! OpenCASCADE kernel of the model
    INTEGER(I4B), INTENT(IN) :: pointTags(:)
    !! tags of the points the spline goes through
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: tag
    !! tag of the spline; if absent, Gmsh selects a new tag
    INTEGER(I4B) :: ans
  END FUNCTION obj_AddSpline
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

INTERFACE
  MODULE FUNCTION obj_AddBSpline( &
    obj, pointTags, tag, degree, weights, knots, multiplicities) RESULT(ans)
    CLASS(GmshModelOcc_), INTENT(INOUT) :: obj
    INTEGER(I4B), INTENT(IN) :: pointTags(:)
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: multiplicities(:)
    REAL(DFP), OPTIONAL, INTENT(IN) :: weights(:), knots(:)
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: tag
    INTEGER(I4B), INTENT(IN) :: degree
    INTEGER(I4B) :: ans
  END FUNCTION obj_AddBSpline
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

INTERFACE
  MODULE FUNCTION obj_AddBezier(obj, pointTags, tag) RESULT(ans)
    CLASS(GmshModelOcc_), INTENT(INOUT) :: obj
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: tag
    INTEGER(I4B), INTENT(IN) :: pointTags(:)
    INTEGER(I4B) :: ans
  END FUNCTION obj_AddBezier
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

INTERFACE
  MODULE FUNCTION obj_AddWire(obj, curveTags, tag, checkClosed) RESULT(ans)
    CLASS(GmshModelOcc_), INTENT(IN) :: obj
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: tag
    INTEGER(I4B), INTENT(IN) :: curveTags(:)
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: checkClosed
    INTEGER(I4B) :: ans
  END FUNCTION obj_AddWire
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

INTERFACE
  MODULE FUNCTION obj_AddCurveLoop(obj, curveTags, tag) &
    RESULT(ans)
    CLASS(GmshModelOcc_), INTENT(IN) :: obj
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: tag
    INTEGER(I4B), INTENT(IN) :: curveTags(:)
    INTEGER(I4B) :: ans
  END FUNCTION obj_AddCurveLoop
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

INTERFACE
  MODULE FUNCTION obj_AddRectangle( &
    obj, x, y, z, dx, dy, tag, roundedRadius) RESULT(ans)
    CLASS(GmshModelOcc_), INTENT(INOUT) :: obj
    REAL(DFP), INTENT(IN) :: x, y, z, dx, dy, roundedRadius
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: tag
    INTEGER(I4B) :: ans
  END FUNCTION obj_AddRectangle
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-18
! summary: Add a disk in the OpenCASCADE CAD representation
!
! Adds the disk with center (`xc`, `yc`, `zc`), radius `rx` along the
! x-axis and radius `ry` along the y-axis, in the plane normal to the
! z-axis. OpenCASCADE needs `rx` >= `ry`.
!
! Changes:
!   - 2026-12-22: the C binding follows the gmsh 5.0 API; no `zAxis` and
!     no `xAxis` are given. Before, gmsh read wrong arguments and crashed
!     (#1932).
!
! Returns: the tag of the disk.
!
! Examples
!
! - [test 1](|classes|GmshAPI/examples/AddDisk_test_1.F90)
!
! See also: [[GmshModelOcc_:AddCircle]]

INTERFACE
  MODULE FUNCTION obj_AddDisk(obj, xc, yc, zc, rx, ry, tag) RESULT(ans)
    CLASS(GmshModelOcc_), INTENT(INOUT) :: obj
    !! OpenCASCADE kernel of the model
    REAL(DFP), INTENT(IN) :: xc, yc, zc, rx, ry
    !! center, radius along the x-axis and radius along the y-axis
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: tag
    !! tag of the disk; if absent, Gmsh selects a new tag
    INTEGER(I4B) :: ans
  END FUNCTION obj_AddDisk
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

INTERFACE
  MODULE FUNCTION obj_AddPlaneSurface(obj, wireTags, tag) RESULT(ans)
    CLASS(GmshModelOcc_), INTENT(INOUT) :: obj
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: tag
    INTEGER(I4B), INTENT(IN) :: wireTags(:)
    INTEGER(I4B) :: ans
  END FUNCTION obj_AddPlaneSurface
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-18
! summary: Add a surface that fills a wire, in OpenCASCADE
!
! Adds the surface that fills the curve loop (wire) `wireTag`. If
! `pointTags` is not empty, the surface goes through these points. The
! routine uses the default options of Gmsh: degree 2, 15 points on the
! curves, 2 iterations, not anisotropic, tolerances tol2d = 1e-5,
! tol3d = 1e-4, tolAng = 0.01 and tolCurv = 0.1, maximal degree 8 and at
! most 9 segments.
!
! Changes:
!   - 2026-12-22: the C binding follows the gmsh 5.0 API and passes the
!     default options. Before, gmsh read wrong arguments and crashed
!     (#1932).
!
! Returns: the tag of the surface.
!
! Examples
!
! - [test 1](|classes|GmshAPI/examples/AddDisk_test_1.F90)
!
! See also: [[GmshModelOcc_:AddWire]]

INTERFACE
  MODULE FUNCTION obj_AddSurfaceFilling(obj, wireTag, tag, pointTags) &
    RESULT(ans)
    CLASS(GmshModelOcc_), INTENT(INOUT) :: obj
    !! OpenCASCADE kernel of the model
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: tag
    !! tag of the surface; if absent, Gmsh selects a new tag
    INTEGER(I4B), INTENT(IN) :: wireTag, pointTags(:)
    !! tag of the wire, and tags of the points the surface goes through
    !! (may be empty)
    INTEGER(I4B) :: ans
  END FUNCTION obj_AddSurfaceFilling
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

INTERFACE
  MODULE FUNCTION obj_AddBSplineFilling(obj, wireTag, tag, typeOfFilling) &
    RESULT(ans)
    CLASS(GmshModelOcc_), INTENT(INOUT) :: obj
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: tag
    INTEGER(I4B), INTENT(IN) :: wireTag
    CHARACTER(LEN=*), OPTIONAL, INTENT(IN) :: typeOfFilling
    INTEGER(I4B) :: ans
  END FUNCTION obj_AddBSplineFilling
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

INTERFACE
  MODULE FUNCTION obj_AddBezierFilling(obj, wireTag, tag, typeOfFilling) &
    RESULT(ans)
    CLASS(GmshModelOcc_), INTENT(INOUT) :: obj
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: tag
    INTEGER(I4B), INTENT(IN) :: wireTag
    CHARACTER(LEN=*), OPTIONAL, INTENT(IN) :: typeOfFilling
    INTEGER(I4B) :: ans
  END FUNCTION obj_AddBezierFilling
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

INTERFACE
  MODULE FUNCTION obj_AddBSplineSurface( &
    obj, pointTags, numPointsU, tag, degreeU, degreeV, weights, knotsU, &
    knotsV, multiplicitiesU, multiplicitiesV, wireTags, wire3D) &
    RESULT(ans)
    CLASS(GmshModelOcc_), INTENT(INOUT) :: obj
    INTEGER(I4B), INTENT(IN) :: pointTags(:)
    INTEGER(I4B), INTENT(IN) :: numPointsU, degreeU, degreeV
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: multiplicitiesU(:)
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: multiplicitiesV(:)
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: wireTags(:), wire3D
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: tag
    REAL(DFP), OPTIONAL, INTENT(IN) :: weights(:)
    REAL(DFP), OPTIONAL, INTENT(IN) :: knotsU(:)
    REAL(DFP), OPTIONAL, INTENT(IN) :: knotsV(:)
    INTEGER(I4B) :: ans
  END FUNCTION obj_AddBSplineSurface
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

INTERFACE
  MODULE FUNCTION obj_AddBezierSurface(obj, pointTags, numPointsU, &
                                       tag, wireTags, wire3D) RESULT(ans)
    CLASS(GmshModelOcc_), INTENT(INOUT) :: obj
    INTEGER(I4B), INTENT(IN) :: pointTags(:), numPointsU
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: tag, wireTags(:), wire3D
    INTEGER(I4B) :: ans
  END FUNCTION obj_AddBezierSurface
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

INTERFACE
  MODULE FUNCTION obj_AddTrimmedSurface(obj, surfaceTag, wireTags, &
                                        wire3D, tag) RESULT(ans)
    CLASS(GmshModelOcc_), INTENT(INOUT) :: obj
    INTEGER(I4B), INTENT(IN) :: wireTags(:)
    INTEGER(I4B), INTENT(IN) :: surfaceTag
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: tag, wire3D
    INTEGER(I4B) :: ans
  END FUNCTION obj_AddTrimmedSurface
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

INTERFACE
  MODULE FUNCTION obj_AddSurfaceLoop(obj, surfaceTags, tag, sewing) &
    RESULT(ans)
    CLASS(GmshModelOcc_), INTENT(INOUT) :: obj
    INTEGER(I4B), INTENT(IN) :: surfaceTags(:)
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: tag, sewing
    INTEGER(I4B) :: ans
  END FUNCTION obj_AddSurfaceLoop
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

INTERFACE
  MODULE FUNCTION obj_AddVolume(obj, shellTags, tag) RESULT(ans)
    CLASS(GmshModelOcc_), INTENT(INOUT) :: obj
    INTEGER(I4B), INTENT(IN) :: shellTags(:)
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: tag
    INTEGER(I4B) :: ans
  END FUNCTION obj_AddVolume
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

INTERFACE
  MODULE FUNCTION obj_AddSphere( &
    obj, xc, yc, zc, radius, tag, angle1, angle2, angle3) RESULT(ans)
    CLASS(GmshModelOcc_), INTENT(INOUT) :: obj
    REAL(DFP), INTENT(IN) :: xc, yc, zc, radius
    REAL(DFP), OPTIONAL, INTENT(IN) :: angle1, angle2, angle3
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: tag
    INTEGER(I4B) :: ans
  END FUNCTION obj_AddSphere
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

INTERFACE
  MODULE FUNCTION obj_AddBox(obj, x, y, z, dx, dy, dz, tag) &
    RESULT(ans)
    CLASS(GmshModelOcc_), INTENT(INOUT) :: obj
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: tag
    REAL(DFP), INTENT(IN) :: x, y, z, dx, dy, dz
    INTEGER(I4B) :: ans
  END FUNCTION obj_AddBox
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

INTERFACE
  MODULE FUNCTION obj_AddCylinder(obj, x, y, z, dx, dy, dz, r, tag, angle) &
    RESULT(ans)
    CLASS(GmshModelOcc_), INTENT(INOUT) :: obj
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: tag
    REAL(DFP), INTENT(IN) :: x, y, z, dx, dy, dz, r
    REAL(DFP), OPTIONAL, INTENT(IN) :: angle
    INTEGER(I4B) :: ans
  END FUNCTION obj_AddCylinder
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

INTERFACE
  MODULE FUNCTION obj_AddCone(obj, x, y, z, dx, dy, dz, r1, r2, tag, angle) &
    RESULT(ans)
    CLASS(GmshModelOcc_), INTENT(IN) :: obj
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: tag
    REAL(DFP), INTENT(IN) :: x, y, z, dx, dy, dz, r1, r2
    REAL(DFP), OPTIONAL, INTENT(IN) :: angle
    INTEGER(I4B) :: ans
  END FUNCTION obj_AddCone
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-18
! summary: Add a wedge in the OpenCASCADE CAD representation
!
! Adds the right angular wedge with the right-angle point (`x`, `y`,
! `z`) and the extents `dx`, `dy` and `dz` along the x-, y- and z-axes.
! `ltx` is the top extent along the x-axis (default 0).
!
! Changes:
!   - 2026-12-22: the C binding follows the gmsh 5.0 API; no `zAxis` is
!     given. Before, gmsh read wrong arguments and crashed (#1932).
!
! Returns: the tag of the wedge.
!
! Examples
!
! - [test 1](|classes|GmshAPI/examples/AddWedge_test_1.F90)


INTERFACE
  MODULE FUNCTION obj_AddWedge(obj, x, y, z, dx, dy, dz, tag, ltx) &
    RESULT(ans)
    CLASS(GmshModelOcc_), INTENT(INOUT) :: obj
    !! OpenCASCADE kernel of the model
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: tag
    !! tag of the wedge; if absent, Gmsh selects a new tag
    REAL(DFP), INTENT(IN) :: x, y, z, dx, dy, dz
    !! right-angle point and extents along the x-, y- and z-axes
    REAL(DFP), OPTIONAL, INTENT(IN) :: ltx
    !! top extent along the x-axis; default 0
    INTEGER(I4B) :: ans
  END FUNCTION obj_AddWedge
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-18
! summary: Add a torus in the OpenCASCADE CAD representation
!
! Adds the torus with center (`x`, `y`, `z`) around the z-axis. `r1` is
! the radius of the center circle and `r2` the radius of the section.
! `angle` is the angular opening, from 0 to 2 pi (default 2 pi).
!
! Changes:
!   - 2026-12-22: the C binding follows the gmsh 5.0 API; no `zAxis` is
!     given. Before, gmsh read wrong arguments and crashed (#1932).
!
! Returns: the tag of the torus.
!
! Examples
!
! - [test 1](|classes|GmshAPI/examples/AddWedge_test_1.F90)


INTERFACE
  MODULE FUNCTION obj_AddTorus(obj, x, y, z, r1, r2, tag, angle) &
    RESULT(ans)
    CLASS(GmshModelOcc_), INTENT(INOUT) :: obj
    !! OpenCASCADE kernel of the model
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: tag
    !! tag of the torus; if absent, Gmsh selects a new tag
    REAL(DFP), INTENT(IN) :: x, y, z, r1, r2
    !! center, radius of the center circle and radius of the section
    REAL(DFP), OPTIONAL, INTENT(IN) :: angle
    !! angular opening (radians); default 2 pi
    INTEGER(I4B) :: ans
  END FUNCTION obj_AddTorus
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-18
! summary: Add a volume or surfaces through wires, in OpenCASCADE
!
! Adds a volume (if `makeSolid` is 1, the default) or surfaces through
! the wires `wireTags`. If `makeRuled` is 1, the surfaces on the boundary
! are ruled surfaces (default 0). If `maxDegree` is positive, it is the
! maximal degree of the surfaces (default -1). The new entities are
! returned in `outDimTags`. The routine uses the Gmsh defaults for the
! continuity and the parametrization, and no smoothing.
!
! Changes:
!   - 2026-12-22: the C binding follows the gmsh 5.0 API. Before, gmsh
!     read wrong arguments and crashed (#1932). The routine returns the
!     error code of Gmsh; it returned an undefined value before.
!
! Returns: 0 on success, else the error code of Gmsh.
!
! Examples
!
! - [test 1](|classes|GmshAPI/examples/AddWedge_test_1.F90)
!
! See also: [[GmshModelOcc_:AddWire]]

INTERFACE
  MODULE FUNCTION obj_AddThruSections( &
    obj, wireTags, outDimTags, tag, makeSolid, makeRuled, maxDegree) &
    RESULT(ans)
    CLASS(GmshModelOcc_), INTENT(INOUT) :: obj
    !! OpenCASCADE kernel of the model
    INTEGER(I4B), INTENT(IN) :: wireTags(:)
    !! tags of the wires
    INTEGER(I4B), ALLOCATABLE, INTENT(OUT) :: outDimTags(:)
    !! new entities as pairs: dim1, tag1, dim2, tag2, ...
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: tag, makeSolid, makeRuled, &
                                          maxDegree
    !! tag of the volume (if absent, Gmsh selects a new tag), make a
    !! volume (1, default) or surfaces (0), ruled surfaces (1) or not
    !! (0, default), maximal degree (default -1: no limit)
    INTEGER(I4B) :: ans
  END FUNCTION obj_AddThruSections
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

INTERFACE
  MODULE FUNCTION obj_Synchronize(obj) RESULT(ans)
    CLASS(GmshModelOcc_), INTENT(INOUT) :: obj
    INTEGER(I4B) :: ans
  END FUNCTION obj_Synchronize
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE GmshModelOcc_Class
