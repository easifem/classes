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

MODULE GmshModelOccInterface
USE ISO_C_BINDING, ONLY: C_INT
USE ISO_C_BINDING, ONLY: C_DOUBLE
USE ISO_C_BINDING, ONLY: C_SIZE_T
USE ISO_C_BINDING, ONLY: C_PTR
USE ISO_C_BINDING, ONLY: C_CHAR
IMPLICIT NONE
PRIVATE

PUBLIC :: gmshModelOccAddPoint
PUBLIC :: gmshModelOccAddLine
PUBLIC :: gmshModelOccAddCircleArc
PUBLIC :: gmshModelOccAddCircle
PUBLIC :: gmshModelOccAddEllipseArc
PUBLIC :: gmshModelOccAddEllipse
PUBLIC :: gmshModelOccAddSpline
PUBLIC :: gmshModelOccAddBSpline
PUBLIC :: gmshModelOccAddBezier
PUBLIC :: gmshModelOccAddWire
PUBLIC :: gmshModelOccAddCurveLoop
PUBLIC :: gmshModelOccAddRectangle
PUBLIC :: gmshModelOccAddDisk
PUBLIC :: gmshModelOccAddPlaneSurface
PUBLIC :: gmshModelOccAddSurfaceFilling
PUBLIC :: gmshModelOccAddBSplineFilling
PUBLIC :: gmshModelOccAddBezierFilling
PUBLIC :: gmshModelOccAddBSplineSurface
PUBLIC :: gmshModelOccAddBezierSurface
PUBLIC :: gmshModelOccAddTrimmedSurface
PUBLIC :: gmshModelOccAddSurfaceLoop
PUBLIC :: gmshModelOccAddVolume
PUBLIC :: gmshModelOccAddSphere
PUBLIC :: gmshModelOccAddBox
PUBLIC :: gmshModelOccAddCylinder
PUBLIC :: gmshModelOccAddCone
PUBLIC :: gmshModelOccAddWedge
PUBLIC :: gmshModelOccAddTorus
PUBLIC :: gmshModelOccAddThruSections
PUBLIC :: gmshModelOccAddThickSolid
PUBLIC :: gmshModelOccExtrude
PUBLIC :: gmshModelOccRevolve
PUBLIC :: gmshModelOccAddPipe
PUBLIC :: gmshModelOccFillet
PUBLIC :: gmshModelOccChamfer
PUBLIC :: gmshModelOccFuse
PUBLIC :: gmshModelOccIntersect
PUBLIC :: gmshModelOccCut
PUBLIC :: gmshModelOccFragment
PUBLIC :: gmshModelOccTranslate
PUBLIC :: gmshModelOccRotate
PUBLIC :: gmshModelOccDilate
PUBLIC :: gmshModelOccMirror
PUBLIC :: gmshModelOccSymmetrize
PUBLIC :: gmshModelOccAffineTransform
PUBLIC :: gmshModelOccCopy
PUBLIC :: gmshModelOccRemove
PUBLIC :: gmshModelOccRemoveAllDuplicates
PUBLIC :: gmshModelOccHealShapes
PUBLIC :: gmshModelOccImportShapes
PUBLIC :: gmshModelOccImportShapesNativePointer
PUBLIC :: gmshModelOccGetEntities
PUBLIC :: gmshModelOccGetEntitiesInBoundingBox
PUBLIC :: gmshModelOccGetBoundingBox
PUBLIC :: gmshModelOccGetMass
PUBLIC :: gmshModelOccGetCenterOfMass
PUBLIC :: gmshModelOccGetMatrixOfInertia
PUBLIC :: gmshModelOccGetMaxTag
PUBLIC :: gmshModelOccSetMaxTag
PUBLIC :: gmshModelOccSynchronize

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

! Add a geometrical point in the OpenCASCADE CAD representation, at
! coordinates (`x', `y', `z'). If `meshSize' is > 0, add a meshing constraint
! at that point. If `tag' is positive, set the tag explicitly; otherwise a
! new tag is selected automatically. Return the tag of the point. (Note that
! the point will be added in the current model only after `synchronize' is
! called. This behavior holds for all the entities added in the occ module.)
!
! GMSH_API int gmshModelOccAddPoint(const double x,
!                                   const double y,
!                                   const double z,
!                                   const double meshSize,
!                                   const int tag,
!                                   int *ierr);

INTERFACE
  FUNCTION gmshModelOccAddPoint(x, y, z, meshSize, tag, ierr) RESULT(ans) &
    & BIND(C, NAME="gmshModelOccAddPoint")
    IMPORT
    REAL(C_DOUBLE), VALUE, INTENT(IN) :: x, y, z, meshSize
    INTEGER(C_INT), VALUE, INTENT(IN) :: tag
    INTEGER(C_INT), INTENT(OUT) :: ierr
    INTEGER(C_INT) :: ans
  END FUNCTION gmshModelOccAddPoint
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

! Add a straight line segment in the OpenCASCADE CAD representation, between
! the two points with tags `startTag' and `endTag'. If `tag' is positive, set
! the tag explicitly; otherwise a new tag is selected automatically. Return
! the tag of the line.
!
! GMSH_API int gmshModelOccAddLine(const int startTag,
!                                  const int endTag,
!                                  const int tag,
!                                  int *ierr);

INTERFACE
  FUNCTION gmshModelOccAddLine(startTag, endTag, tag, ierr) RESULT(ans) &
    & BIND(C, NAME="gmshModelOccAddLine")
    IMPORT
    INTEGER(C_INT), VALUE, INTENT(IN) :: startTag, endTag, tag
    INTEGER(C_INT), INTENT(OUT) :: ierr
    INTEGER(C_INT) :: ans
  END FUNCTION gmshModelOccAddLine
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

! Add a circle arc in the OpenCASCADE CAD representation, between the two
! points with tags `startTag' and `endTag', with middle point `middleTag'. If
! `center' is true, the middle point is the center of the circle; otherwise
! the circle goes through the middle point. If `tag' is positive, set the tag
! explicitly; otherwise a new tag is selected automatically. Return the tag of
! the circle arc.
!
! GMSH_API int gmshModelOccAddCircleArc(
!   const int startTag,
!   const int middleTag,
!   const int endTag,
!   const int tag,
!   const int center,
!   int * ierr);

INTERFACE
  FUNCTION gmshModelOccAddCircleArc(startTag, middleTag, endTag, tag, &
                                    center, ierr) RESULT(ans) &
    BIND(C, NAME="gmshModelOccAddCircleArc")
    IMPORT
    INTEGER(C_INT), VALUE, INTENT(IN) :: startTag, middleTag, endTag, tag
    INTEGER(C_INT), VALUE, INTENT(IN) :: center
    INTEGER(C_INT), INTENT(OUT) :: ierr
    INTEGER(C_INT) :: ans
  END FUNCTION gmshModelOccAddCircleArc
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

! Add a circle of center (`x', `y', `z') and radius `r' in the OpenCASCADE CAD
! representation. If `tag' is positive, set the tag explicitly; otherwise a
! new tag is selected automatically. If `angle1' and `angle2' are specified,
! create a circle arc between the two angles. If a vector `zAxis' of size 3 is
! provided, use it as the normal to the circle plane (z-axis). If a vector
! `xAxis' of size 3 is provided in addition to `zAxis', use it to define the
! x-axis. Return the tag of the circle.
!
! GMSH_API int gmshModelOccAddCircle(
!   const double x,
!   const double y,
!   const double z,
!   const double r,
!   const int tag,
!   const double angle1,
!   const double angle2,
!   const double * zAxis,
!   const size_t zAxis_n,
!   const double * xAxis,
!   const size_t xAxis_n,
!   int * ierr);

INTERFACE
  FUNCTION gmshModelOccAddCircle(x, y, z, r, tag, angle1, angle2, zAxis, &
                                 zAxis_n, xAxis, xAxis_n, ierr) RESULT(ans) &
    BIND(C, NAME="gmshModelOccAddCircle")
    IMPORT
    INTEGER(C_INT), VALUE, INTENT(IN) :: tag
    REAL(C_DOUBLE), VALUE, INTENT(IN) :: x, y, z, r, angle1, angle2
    INTEGER(C_SIZE_T), VALUE, INTENT(IN) :: zAxis_n, xAxis_n
    REAL(C_DOUBLE), INTENT(IN) :: zAxis(zAxis_n), xAxis(xAxis_n)
    INTEGER(C_INT), INTENT(OUT) :: ierr
    INTEGER(C_INT) :: ans
  END FUNCTION gmshModelOccAddCircle
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

! Add an ellipse arc in the OpenCASCADE CAD representation, between the two
! points `startTag' and `endTag', and with center `centerTag' and major axis
! point `majorTag'. If `tag' is positive, set the tag explicitly; otherwise a
! new tag is selected automatically. Return the tag of the ellipse arc. Note
! that OpenCASCADE does not allow creating ellipse arcs with the major radius
! smaller than the minor radius.
!
! GMSH_API int gmshModelOccAddEllipseArc(const int startTag,
!                                        const int centerTag,
!                                        const int majorTag,
!                                        const int endTag,
!                                        const int tag,
!                                        int *ierr);

INTERFACE
  FUNCTION gmshModelOccAddEllipseArc(startTag, centerTag, majorTag, endTag, &
    & tag, ierr) RESULT(ans) &
    & BIND(C, NAME="gmshModelOccAddEllipseArc")
    IMPORT
    INTEGER(C_INT), VALUE, INTENT(IN) :: tag, startTag, centerTag, &
                                         majorTag, endTag
    INTEGER(C_INT), INTENT(OUT) :: ierr
    INTEGER(C_INT) :: ans
  END FUNCTION gmshModelOccAddEllipseArc
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

! Add an ellipse of center (`x', `y', `z') and radii `r1' and `r2' (with `r1'
! >= `r2') along the x- and y-axes, respectively, in the OpenCASCADE CAD
! representation. If `tag' is positive, set the tag explicitly; otherwise a
! new tag is selected automatically. If `angle1' and `angle2' are specified,
! create an ellipse arc between the two angles. If a vector `zAxis' of size 3
! is provided, use it as the normal to the ellipse plane (z-axis). If a vector
! `xAxis' of size 3 is provided in addition to `zAxis', use it to define the
! x-axis. Return the tag of the ellipse.
!
! GMSH_API int gmshModelOccAddEllipse(
!   const double x,
!   const double y,
!   const double z,
!   const double r1,
!   const double r2,
!   const int tag,
!   const double angle1,
!   const double angle2,
!   const double * zAxis,
!   const size_t zAxis_n,
!   const double * xAxis,
!   const size_t xAxis_n,
!   int * ierr);

INTERFACE
  FUNCTION gmshModelOccAddEllipse(x, y, z, r1, r2, tag, angle1, angle2, &
                                  zAxis, zAxis_n, xAxis, xAxis_n, ierr) &
    RESULT(ans) BIND(C, NAME="gmshModelOccAddEllipse")
    IMPORT
    INTEGER(C_INT), VALUE, INTENT(IN) :: tag
    REAL(C_DOUBLE), VALUE, INTENT(IN) :: x, y, z, r1, r2, angle1, angle2
    INTEGER(C_SIZE_T), VALUE, INTENT(IN) :: zAxis_n, xAxis_n
    REAL(C_DOUBLE), INTENT(IN) :: zAxis(zAxis_n), xAxis(xAxis_n)
    INTEGER(C_INT), INTENT(OUT) :: ierr
    INTEGER(C_INT) :: ans
  END FUNCTION gmshModelOccAddEllipse
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

! Add a spline (C2 b-spline) curve in the OpenCASCADE CAD representation,
! going through the points `pointTags'. If `tag' is positive, set the tag
! explicitly; otherwise a new tag is selected automatically. Create a periodic
! curve if the first and last points are the same. Return the tag of the
! spline curve. If the `tangents' vector contains 6 entries, use them as
! concatenated x, y, z components of the initial and final tangents of the
! b-spline; if it contains 3 times as many entries as the number of points,
! use them as concatenated x, y, z components of the tangents at each point,
! unless the norm of the tangent is zero.
!
! GMSH_API int gmshModelOccAddSpline(
!   const int * pointTags,
!   const size_t pointTags_n,
!   const int tag,
!   const double * tangents,
!   const size_t tangents_n,
!   int * ierr);

INTERFACE
  FUNCTION gmshModelOccAddSpline(pointTags, pointTags_n, tag, tangents, &
                                 tangents_n, ierr) RESULT(ans) &
    BIND(C, NAME="gmshModelOccAddSpline")
    IMPORT
    INTEGER(C_SIZE_T), VALUE, INTENT(IN) :: pointTags_n
    INTEGER(C_INT), INTENT(IN) :: pointTags(pointTags_n)
    INTEGER(C_INT), VALUE, INTENT(IN) :: tag
    INTEGER(C_SIZE_T), VALUE, INTENT(IN) :: tangents_n
    REAL(C_DOUBLE), INTENT(IN) :: tangents(tangents_n)
    INTEGER(C_INT), INTENT(OUT) :: ierr
    INTEGER(C_INT) :: ans
  END FUNCTION gmshModelOccAddSpline
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

! Add a b-spline curve of degree `degree' in the OpenCASCADE CAD
! representation, with `pointTags' control points. If `weights', `knots' or
! `multiplicities' are not provided, default parameters are computed
! automatically. If `tag' is positive, set the tag explicitly; otherwise a
! new tag is selected automatically. Create a periodic curve if the first and
! last points are the same. Return the tag of the b-spline curve. */
!
! GMSH_API int gmshModelOccAddBSpline(
! int *pointTags, size_t pointTags_n,
! const int tag,
! const int degree,
! double *weights, size_t weights_n,
! double *knots, size_t knots_n,
! int *multiplicities, size_t multiplicities_n,
! int *ierr);

INTERFACE
  FUNCTION gmshModelOccAddBSpline(pointTags, pointTags_n, tag, degree, &
    & weights, weights_n, knots, knots_n, multiplicities, multiplicities_n, &
    & ierr) RESULT(ans) &
    & BIND(C, NAME="gmshModelOccAddBSpline")
    IMPORT
    INTEGER(C_SIZE_T), VALUE, INTENT(IN) :: pointTags_n, weights_n, &
                                            multiplicities_n, knots_n
    INTEGER(C_INT), INTENT(IN) :: pointTags(pointTags_n), &
                                  multiplicities(multiplicities_n)
    REAL(C_DOUBLE), INTENT(IN) :: weights(weights_n), knots(knots_n)
    INTEGER(C_INT), VALUE, INTENT(IN) :: tag, degree
    INTEGER(C_INT), INTENT(OUT) :: ierr
    INTEGER(C_INT) :: ans
  END FUNCTION gmshModelOccAddBSpline
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

! Add a Bezier curve in the OpenCASCADE CAD representation, with `pointTags'
! control points. If `tag' is positive, set the tag explicitly; otherwise a
! new tag is selected automatically. Return the tag of the Bezier curve. */
!
! GMSH_API int gmshModelOccAddBezier(int *pointTags, size_t pointTags_n,
!                                    const int tag,
!                                    int *ierr);

INTERFACE
  FUNCTION gmshModelOccAddBezier(pointTags, pointTags_n, tag, ierr) &
    & RESULT(ans) BIND(C, NAME="gmshModelOccAddBezier")
    IMPORT
    INTEGER(C_SIZE_T), VALUE, INTENT(IN) :: pointTags_n
    INTEGER(C_INT), INTENT(IN) :: pointTags(pointTags_n)
    INTEGER(C_INT), VALUE, INTENT(IN) :: tag
    INTEGER(C_INT), INTENT(OUT) :: ierr
    INTEGER(C_INT) :: ans
  END FUNCTION gmshModelOccAddBezier
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

! Add a wire (open or closed) in the OpenCASCADE CAD representation, formed
! by the curves `curveTags'. Note that an OpenCASCADE wire can be made of
! curves that share geometrically identical (but topologically different)
! points. If `tag' is positive, set the tag explicitly; otherwise a new tag
! is selected automatically. Return the tag of the wire. */
!
! GMSH_API int gmshModelOccAddWire(int *curveTags, size_t curveTags_n,
!                                  const int tag,
!                                  const int checkClosed,
!                                  int *ierr);

INTERFACE
  FUNCTION gmshModelOccAddWire( &
    curveTags, curveTags_n, tag, checkClosed, ierr) &
    RESULT(ans) BIND(C, NAME="gmshModelOccAddWire")
    IMPORT
    INTEGER(C_SIZE_T), VALUE, INTENT(IN) :: curveTags_n
    INTEGER(C_INT), INTENT(IN) :: curveTags(curveTags_n)
    INTEGER(C_INT), VALUE, INTENT(IN) :: tag, checkClosed
    INTEGER(C_INT), INTENT(OUT) :: ierr
    INTEGER(C_INT) :: ans
  END FUNCTION gmshModelOccAddWire
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

! Add a curve loop (a closed wire) in the OpenCASCADE CAD representation,
! formed by the curves `curveTags'. `curveTags' should contain tags of curves
! forming a closed loop. Note that an OpenCASCADE curve loop can be made of
! curves that share geometrically identical (but topologically different)
! points. If `tag' is positive, set the tag explicitly; otherwise a new tag
! is selected automatically. Return the tag of the curve loop. */
!
! GMSH_API int gmshModelOccAddCurveLoop(int *curveTags, size_t curveTags_n,
!                                       const int tag,
!                                       int *ierr);

INTERFACE
  FUNCTION gmshModelOccAddCurveLoop(curveTags, curveTags_n, tag, ierr) &
    & RESULT(ans) BIND(C, NAME="gmshModelOccAddCurveLoop")
    IMPORT
    INTEGER(C_SIZE_T), VALUE, INTENT(IN) :: curveTags_n
    INTEGER(C_INT), INTENT(IN) :: curveTags(curveTags_n)
    INTEGER(C_INT), VALUE, INTENT(IN) :: tag
    INTEGER(C_INT), INTENT(OUT) :: ierr
    INTEGER(C_INT) :: ans
  END FUNCTION gmshModelOccAddCurveLoop
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

! Add a rectangle in the OpenCASCADE CAD representation, with lower left
! corner at (`x', `y', `z') and upper right corner at (`x' + `dx', `y' +
! `dy', `z'). If `tag' is positive, set the tag explicitly; otherwise a new
! tag is selected automatically. Round the corners if `roundedRadius' is
! nonzero. Return the tag of the rectangle.
!
! GMSH_API int gmshModelOccAddRectangle(const double x,
!                                       const double y,
!                                       const double z,
!                                       const double dx,
!                                       const double dy,
!                                       const int tag,
!                                       const double roundedRadius,
!                                       int *ierr);

INTERFACE
  FUNCTION gmshModelOccAddRectangle(x, y, z, dx, dy, tag, roundedRadius, &
    & ierr) RESULT(ans) BIND(C, NAME="gmshModelOccAddRectangle")
    IMPORT
    REAL(C_DOUBLE), VALUE, INTENT(IN) :: x, y, z, dx, dy, roundedRadius
    INTEGER(C_INT), VALUE, INTENT(IN) :: tag
    INTEGER(C_INT), INTENT(OUT) :: ierr
    INTEGER(C_INT) :: ans
  END FUNCTION gmshModelOccAddRectangle
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

! Add a disk in the OpenCASCADE CAD representation, with center (`xc', `yc',
! `zc') and radius `rx' along the x-axis and `ry' along the y-axis (`rx' >=
! `ry'). If `tag' is positive, set the tag explicitly; otherwise a new tag is
! selected automatically. If a vector `zAxis' of size 3 is provided, use it as
! the normal to the disk (z-axis). If a vector `xAxis' of size 3 is provided
! in addition to `zAxis', use it to define the x-axis. Return the tag of the
! disk.
!
! GMSH_API int gmshModelOccAddDisk(
!   const double xc,
!   const double yc,
!   const double zc,
!   const double rx,
!   const double ry,
!   const int tag,
!   const double * zAxis,
!   const size_t zAxis_n,
!   const double * xAxis,
!   const size_t xAxis_n,
!   int * ierr);

INTERFACE
  FUNCTION gmshModelOccAddDisk(xc, yc, zc, rx, ry, tag, zAxis, zAxis_n, &
                               xAxis, xAxis_n, ierr) RESULT(ans) &
    BIND(C, NAME="gmshModelOccAddDisk")
    IMPORT
    REAL(C_DOUBLE), VALUE, INTENT(IN) :: xc, yc, zc, rx, ry
    INTEGER(C_INT), VALUE, INTENT(IN) :: tag
    INTEGER(C_SIZE_T), VALUE, INTENT(IN) :: zAxis_n, xAxis_n
    REAL(C_DOUBLE), INTENT(IN) :: zAxis(zAxis_n), xAxis(xAxis_n)
    INTEGER(C_INT), INTENT(OUT) :: ierr
    INTEGER(C_INT) :: ans
  END FUNCTION gmshModelOccAddDisk
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

! Add a plane surface in the OpenCASCADE CAD representation, defined by one
! or more curve loops (or closed wires) `wireTags'. The first curve loop
! defines the exterior contour; additional curve loop define holes. If `tag'
! is positive, set the tag explicitly; otherwise a new tag is selected
! automatically. Return the tag of the surface.
!
! GMSH_API int gmshModelOccAddPlaneSurface(int *wireTags, size_t wireTags_n,
!                                          const int tag,
!                                          int *ierr);

INTERFACE
  FUNCTION gmshModelOccAddPlaneSurface(wireTags, wireTags_n, tag, &
    & ierr) RESULT(ans) BIND(C, NAME="gmshModelOccAddPlaneSurface")
    IMPORT
    INTEGER(C_SIZE_T), VALUE, INTENT(IN) :: wireTags_n
    INTEGER(C_INT), INTENT(IN) :: wireTags(wireTags_n)
    INTEGER(C_INT), VALUE, INTENT(IN) :: tag
    INTEGER(C_INT), INTENT(OUT) :: ierr
    INTEGER(C_INT) :: ans
  END FUNCTION gmshModelOccAddPlaneSurface
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

! Add a surface in the OpenCASCADE CAD representation, filling the curve loop
! `wireTag'. If `tag' is positive, set the tag explicitly; otherwise a new tag
! is selected automatically. Return the tag of the surface. If `pointTags' are
! provided, force the surface to pass through the given points. The other
! optional arguments are `degree' (the degree of the energy criterion to
! minimize for computing the deformation of the surface), `numPointsOnCurves'
! (the average number of points for discretisation of the bounding curves),
! `numIter' (the maximum number of iterations of the optimization process),
! `anisotropic' (improve performance when the ratio of the length along the
! two parametric coordinates of the surface is high), `tol2d' (tolerance to
! the constraints in the parametric plane of the surface), `tol3d' (the
! maximum distance allowed between the support surface and the constraints),
! `tolAng' (the maximum angle allowed between the normal of the surface and
! the constraints), `tolCurv' (the maximum difference of curvature allowed
! between the surface and the constraint), `maxDegree' (the highest degree
! which the polynomial defining the filling surface can have) and,
! `maxSegments' (the largest number of segments which the filling surface can
! have).
!
! GMSH_API int gmshModelOccAddSurfaceFilling(
!   const int wireTag,
!   const int tag,
!   const int * pointTags,
!   const size_t pointTags_n,
!   const int degree,
!   const int numPointsOnCurves,
!   const int numIter,
!   const int anisotropic,
!   const double tol2d,
!   const double tol3d,
!   const double tolAng,
!   const double tolCurv,
!   const int maxDegree,
!   const int maxSegments,
!   int * ierr);

INTERFACE
  FUNCTION gmshModelOccAddSurfaceFilling(wireTag, tag, pointTags, &
                                         pointTags_n, degree, &
                                         numPointsOnCurves, numIter, &
                                         anisotropic, tol2d, tol3d, tolAng, &
                                         tolCurv, maxDegree, maxSegments, &
                                         ierr) RESULT(ans) &
    BIND(C, NAME="gmshModelOccAddSurfaceFilling")
    IMPORT
    INTEGER(C_INT), VALUE, INTENT(IN) :: tag, wireTag
    INTEGER(C_SIZE_T), VALUE, INTENT(IN) :: pointTags_n
    INTEGER(C_INT), INTENT(IN) :: pointTags(pointTags_n)
    INTEGER(C_INT), VALUE, INTENT(IN) :: degree, numPointsOnCurves, &
                                         numIter, anisotropic
    REAL(C_DOUBLE), VALUE, INTENT(IN) :: tol2d, tol3d, tolAng, tolCurv
    INTEGER(C_INT), VALUE, INTENT(IN) :: maxDegree, maxSegments
    INTEGER(C_INT), INTENT(OUT) :: ierr
    INTEGER(C_INT) :: ans
  END FUNCTION gmshModelOccAddSurfaceFilling
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

! Add a BSpline surface in the OpenCASCADE CAD representation, filling the
! curve loop `wireTag'. The curve loop should be made of 2, 3 or 4 BSpline
! curves. The optional `type' argument specifies the type of filling:
! "Stretch" creates the flattest patch, "Curved" (the default) creates the
! most rounded patch, and "Coons" creates a rounded patch with less depth
! than "Curved". If `tag' is positive, set the tag explicitly; otherwise a
! new tag is selected automatically. Return the tag of the surface.
!
! GMSH_API int gmshModelOccAddBSplineFilling(
! const int wireTag,
! const int tag,
! const char *type,
! int *ierr);

INTERFACE
  FUNCTION gmshModelOccAddBSplineFilling(wireTag, tag, typeOfFilling, ierr) &
    RESULT(ans) BIND(C, NAME="gmshModelOccAddBSplineFilling")
    IMPORT
    INTEGER(C_INT), VALUE, INTENT(IN) :: tag, wireTag
    TYPE(C_PTR), VALUE, INTENT(IN) :: typeOfFilling
    INTEGER(C_INT), INTENT(OUT) :: ierr
    INTEGER(C_INT) :: ans
  END FUNCTION gmshModelOccAddBSplineFilling
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

! Add a Bezier surface in the OpenCASCADE CAD representation, filling the
! curve loop `wireTag'. The curve loop should be made of 2, 3 or 4 Bezier
! curves. The optional `type' argument specifies the type of filling:
! "Stretch" creates the flattest patch, "Curved" (the default) creates the
! most rounded patch, and "Coons" creates a rounded patch with less depth
! than "Curved". If `tag' is positive, set the tag explicitly; otherwise a
! new tag is selected automatically. Return the tag of the surface.
!
! GMSH_API int gmshModelOccAddBezierFilling(const int wireTag,
!                                           const int tag,
!                                           const char *type,
!                                           int *ierr);

INTERFACE
  FUNCTION gmshModelOccAddBezierFilling(wireTag, tag, typeOfFilling, ierr) &
    & RESULT(ans) &
    & BIND(C, NAME="gmshModelOccAddBezierFilling")
    IMPORT
    INTEGER(C_INT), VALUE, INTENT(IN) :: tag, wireTag
    TYPE(C_PTR), VALUE, INTENT(IN) :: typeOfFilling
    INTEGER(C_INT), INTENT(OUT) :: ierr
    INTEGER(C_INT) :: ans
  END FUNCTION gmshModelOccAddBezierFilling
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

! Add a b-spline surface of degree `degreeU' x `degreeV' in the OpenCASCADE
! CAD representation, with `pointTags' control points given as a single
! vector [Pu1v1, ... Pu`numPointsU'v1, Pu1v2, ...]. If `weights', `knotsU',
! `knotsV', `multiplicitiesU' or `multiplicitiesV' are not provided, default
! parameters are computed automatically. If `tag' is positive, set the tag
! explicitly; otherwise a new tag is selected automatically. If `wireTags' is
! provided, trim the b-spline patch using the provided wires: the first wire
! defines the external contour, the others define holes. If `wire3D' is set,
! consider wire curves as 3D curves and project them on the b-spline surface;
! otherwise consider the wire curves as defined in the parametric space of
! the surface. Return the tag of the b-spline surface.
!
! GMSH_API int gmshModelOccAddBSplineSurface(
! int *pointTags, size_t pointTags_n,
! const int numPointsU,
! const int tag,
! const int degreeU,
! const int degreeV,
! double *weights, size_t weights_n,
! double *knotsU, size_t knotsU_n,
! double *knotsV, size_t knotsV_n,
! int *multiplicitiesU, size_t multiplicitiesU_n,
! int *multiplicitiesV, size_t multiplicitiesV_n,
! int *wireTags, size_t wireTags_n,
! const int wire3D,
! int *ierr);

INTERFACE
  FUNCTION gmshModelOccAddBSplineSurface( &
    pointTags, pointTags_n, numPointsU, &
    tag, degreeU, degreeV, weights, weights_n, knotsU, knotsU_n, &
    knotsV, knotsV_n, multiplicitiesU, multiplicitiesU_n, &
    multiplicitiesV, multiplicitiesV_n, wireTags, wireTags_n, wire3D, ierr) &
    RESULT(ans) BIND(C, NAME="gmshModelOccAddBSplineSurface")
    IMPORT
    INTEGER(C_SIZE_T), VALUE, INTENT(IN) :: pointTags_n, weights_n, &
                                            knotsU_n, knotsV_n, &
                                            multiplicitiesU_n
    INTEGER(C_SIZE_T), VALUE, INTENT(IN) :: multiplicitiesV_n, wireTags_n
    INTEGER(C_INT), INTENT(IN) :: pointTags(pointTags_n)
    INTEGER(C_INT), INTENT(IN) :: multiplicitiesU(multiplicitiesU_n)
    INTEGER(C_INT), INTENT(IN) :: multiplicitiesV(multiplicitiesV_n)
    INTEGER(C_INT), INTENT(IN) :: wireTags(wireTags_n)
    INTEGER(C_INT), VALUE, INTENT(IN) :: tag, numPointsU, &
                                         degreeU, degreeV, wire3D
    REAL(C_DOUBLE), INTENT(IN) :: weights(weights_n), &
                                  knotsU(knotsU_n), &
                                  knotsV(knotsV_n)
    INTEGER(C_INT), INTENT(OUT) :: ierr
    INTEGER(C_INT) :: ans
  END FUNCTION gmshModelOccAddBSplineSurface
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

! Add a Bezier surface in the OpenCASCADE CAD representation, with
! `pointTags' control points given as a single vector [Pu1v1, ...
! Pu`numPointsU'v1, Pu1v2, ...]. If `tag' is positive, set the tag
! explicitly; otherwise a new tag is selected automatically. If `wireTags' is
! provided, trim the Bezier patch using the provided wires: the first wire
! defines the external contour, the others define holes. If `wire3D' is set,
! consider wire curves as 3D curves and project them on the Bezier surface;
! otherwise consider the wire curves as defined in the parametric space of
! the surface. Return the tag of the Bezier surface.
!
! GMSH_API int gmshModelOccAddBezierSurface(
! int *pointTags, size_t pointTags_n,
! const int numPointsU,
! const int tag,
! int *wireTags, size_t wireTags_n,
! const int wire3D,
! int *ierr);

INTERFACE
  FUNCTION gmshModelOccAddBezierSurface( &
    pointTags, pointTags_n, numPointsU, tag, wireTags, &
    wireTags_n, wire3D, ierr) RESULT(ans) &
    BIND(C, NAME="gmshModelOccAddBezierSurface")
    IMPORT
    INTEGER(C_SIZE_T), VALUE, INTENT(IN) :: pointTags_n, wireTags_n
    INTEGER(C_INT), INTENT(IN) :: pointTags(pointTags_n), &
                                  wireTags(wireTags_n)
    INTEGER(C_INT), VALUE, INTENT(IN) :: tag, numPointsU, wire3D
    INTEGER(C_INT), INTENT(OUT) :: ierr
    INTEGER(C_INT) :: ans
  END FUNCTION gmshModelOccAddBezierSurface
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

! Trim the surface `surfaceTag' with the wires `wireTags', replacing any
! existing trimming curves. The first wire defines the external contour, the
! others define holes. If `wire3D' is set, consider wire curves as 3D curves
! and project them on the surface; otherwise consider the wire curves as
! defined in the parametric space of the surface. If `tag' is positive, set
! the tag explicitly; otherwise a new tag is selected automatically. Return
! the tag of the trimmed surface.
!
! GMSH_API int gmshModelOccAddTrimmedSurface(&
! const int surfaceTag,
! int *wireTags, size_t wireTags_n,
! const int wire3D,
! const int tag,
! int *ierr);

INTERFACE
  FUNCTION gmshModelOccAddTrimmedSurface( &
    surfaceTag, wireTags, wireTags_n, wire3D, tag, ierr) RESULT(ans) &
    BIND(C, NAME="gmshModelOccAddTrimmedSurface")
    IMPORT
    INTEGER(C_SIZE_T), VALUE, INTENT(IN) :: wireTags_n
    INTEGER(C_INT), INTENT(IN) :: wireTags(wireTags_n)
    INTEGER(C_INT), VALUE, INTENT(IN) :: surfaceTag, tag, wire3D
    INTEGER(C_INT), INTENT(OUT) :: ierr
    INTEGER(C_INT) :: ans
  END FUNCTION gmshModelOccAddTrimmedSurface
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

! Add a surface loop (a closed shell) in the OpenCASCADE CAD representation,
! formed by `surfaceTags`.  If `tag` is positive, set the tag explicitly;
! otherwise a new tag is selected automatically. Return the tag of the
! surface loop. Setting `sewing` allows to build a shell made of  cxvcvb
! surfaces that share geometrically identical
! (but topologically different) curves.
!
! GMSH_API int gmshModelOccAddSurfaceLoop(
! int *surfaceTags, size_t surfaceTags_n,
! const int tag,
! const int sewing,
! int *ierr);

INTERFACE
  FUNCTION gmshModelOccAddSurfaceLoop( &
    surfaceTags, surfaceTags_n, tag, sewing, ierr) RESULT(ans) &
    BIND(C, NAME="gmshModelOccAddSurfaceLoop")
    IMPORT
    INTEGER(C_SIZE_T), VALUE, INTENT(IN) :: surfaceTags_n
    INTEGER(C_INT), INTENT(IN) :: surfaceTags(surfaceTags_n)
    INTEGER(C_INT), VALUE, INTENT(IN) :: tag, sewing
    INTEGER(C_INT), INTENT(OUT) :: ierr
    INTEGER(C_INT) :: ans
  END FUNCTION gmshModelOccAddSurfaceLoop
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

! Add a volume (a region) in the OpenCASCADE CAD representation, defined by
! one or more surface loops `shellTags'. The first surface loop defines the
! exterior boundary; additional surface loop define holes. If `tag' is
! positive, set the tag explicitly; otherwise a new tag is selected
! automatically. Return the tag of the volume.
!
! GMSH_API int gmshModelOccAddVolume(&
! int *shellTags, size_t shellTags_n, const int tag, int *ierr);

INTERFACE
  FUNCTION gmshModelOccAddVolume( &
    shellTags, shellTags_n, tag, ierr) RESULT(ans) &
    BIND(C, NAME="gmshModelOccAddVolume")
    IMPORT
    INTEGER(C_SIZE_T), VALUE, INTENT(IN) :: shellTags_n
    INTEGER(C_INT), INTENT(IN) :: shellTags(shellTags_n)
    INTEGER(C_INT), VALUE, INTENT(IN) :: tag
    INTEGER(C_INT), INTENT(OUT) :: ierr
    INTEGER(C_INT) :: ans
  END FUNCTION gmshModelOccAddVolume
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

! Add a sphere of center (`xc', `yc', `zc') and radius `r' in the OpenCASCADE
! CAD representation. The optional `angle1' and `angle2' arguments define the
! polar angle opening (from -Pi/2 to Pi/2). The optional `angle3' argument
! defines the azimuthal opening (from 0 to 2*Pi). If `tag' is positive, set
! the tag explicitly; otherwise a new tag is selected automatically. Return
! the tag of the sphere.
!
! GMSH_API int gmshModelOccAddSphere(const double xc,
! const double yc,
! const double zc,
! const double radius,
! const int tag,
! const double angle1,
! const double angle2,
! const double angle3,
! int *ierr);

INTERFACE
  FUNCTION gmshModelOccAddSphere( &
    xc, yc, zc, radius, tag, angle1, angle2, angle3, ierr) &
    RESULT(ans) BIND(C, NAME="gmshModelOccAddSphere")
    IMPORT
    INTEGER(C_INT), VALUE, INTENT(IN) :: tag
    REAL(C_DOUBLE), VALUE, INTENT(IN) :: xc, yc, zc, radius, angle1, &
                                         angle2, angle3
    INTEGER(C_INT), INTENT(OUT) :: ierr
    INTEGER(C_INT) :: ans
  END FUNCTION gmshModelOccAddSphere
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

! Add a parallelepipedic box in the OpenCASCADE CAD representation, defined
! by a point (`x', `y', `z') and the extents along the x-, y- and z-axes. If
! `tag' is positive, set the tag explicitly; otherwise a new tag is selected
! automatically. Return the tag of the box.
!
! GMSH_API int gmshModelOccAddBox(
! const double x,
! const double y,
! const double z,
! const double dx,
! const double dy,
! const double dz,
! const int tag,
! int *ierr);

INTERFACE
  FUNCTION gmshModelOccAddBox( &
    x, y, z, dx, dy, dz, tag, ierr) RESULT(ans) &
    BIND(C, NAME="gmshModelOccAddBox")
    IMPORT
    INTEGER(C_INT), VALUE, INTENT(IN) :: tag
    REAL(C_DOUBLE), VALUE, INTENT(IN) :: x, y, z, dx, dy, dz
    INTEGER(C_INT), INTENT(OUT) :: ierr
    INTEGER(C_INT) :: ans
  END FUNCTION gmshModelOccAddBox
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

! Add a cylinder in the OpenCASCADE CAD representation, defined by the center
! (`x', `y', `z') of its first circular face, the 3 components (`dx', `dy',
! `dz') of the vector defining its axis and its radius `r'. The optional
! `angle' argument defines the angular opening (from 0 to 2*Pi). If `tag' is
! positive, set the tag explicitly; otherwise a new tag is selected
! automatically. Return the tag of the cylinder.
!
! GMSH_API int gmshModelOccAddCylinder(const double x,
!                                      const double y,
!                                      const double z,
!                                      const double dx,
!                                      const double dy,
!                                      const double dz,
!                                      const double r,
!                                      const int tag,
!                                      const double angle,
!                                      int *ierr);

INTERFACE
  FUNCTION gmshModelOccAddCylinder( &
    x, y, z, dx, dy, dz, r, tag, angle, ierr) RESULT(ans) &
    BIND(C, NAME="gmshModelOccAddCylinder")
    IMPORT
    INTEGER(C_INT), VALUE, INTENT(IN) :: tag
    REAL(C_DOUBLE), VALUE, INTENT(IN) :: x, y, z, dx, dy, dz, r, angle
    INTEGER(C_INT), INTENT(OUT) :: ierr
    INTEGER(C_INT) :: ans
  END FUNCTION gmshModelOccAddCylinder
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

! Add a cone in the OpenCASCADE CAD representation, defined by the center
! (`x', `y', `z') of its first circular face, the 3 components of the vector
! (`dx', `dy', `dz') defining its axis and the two radii `r1' and `r2' of the
! faces (these radii can be zero). If `tag' is positive, set the tag
! explicitly; otherwise a new tag is selected automatically. `angle' defines
! the optional angular opening (from 0 to 2*Pi). Return the tag of the cone.
!
! GMSH_API int gmshModelOccAddCone(const double x,
!                                  const double y,
!                                  const double z,
!                                  const double dx,
!                                  const double dy,
!                                  const double dz,
!                                  const double r1,
!                                  const double r2,
!                                  const int tag,
!                                  const double angle,
!                                  int *ierr);

INTERFACE
  FUNCTION gmshModelOccAddCone( &
    x, y, z, dx, dy, dz, r1, r2, tag, angle, ierr) RESULT(ans) &
    BIND(C, NAME="gmshModelOccAddCone")
    IMPORT
    INTEGER(C_INT), VALUE, INTENT(IN) :: tag
    REAL(C_DOUBLE), VALUE, INTENT(IN) :: x, y, z, dx, dy, dz, r1, r2, angle
    INTEGER(C_INT), INTENT(OUT) :: ierr
    INTEGER(C_INT) :: ans
  END FUNCTION gmshModelOccAddCone
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

! Add a right angular wedge in the OpenCASCADE CAD representation, defined by
! the right-angle point (`x', `y', `z') and the 3 extends along the x-, y- and
! z-axes (`dx', `dy', `dz'). If `tag' is positive, set the tag explicitly;
! otherwise a new tag is selected automatically. The optional argument `ltx'
! defines the top extent along the x-axis. If a vector `zAxis' of size 3 is
! provided, use it to define the z-axis. Return the tag of the wedge.
!
! GMSH_API int gmshModelOccAddWedge(
!   const double x,
!   const double y,
!   const double z,
!   const double dx,
!   const double dy,
!   const double dz,
!   const int tag,
!   const double ltx,
!   const double * zAxis,
!   const size_t zAxis_n,
!   int * ierr);

INTERFACE
  FUNCTION gmshModelOccAddWedge(x, y, z, dx, dy, dz, tag, ltx, zAxis, &
                                zAxis_n, ierr) RESULT(ans) &
    BIND(C, NAME="gmshModelOccAddWedge")
    IMPORT
    INTEGER(C_INT), VALUE, INTENT(IN) :: tag
    REAL(C_DOUBLE), VALUE, INTENT(IN) :: x, y, z, dx, dy, dz, ltx
    INTEGER(C_SIZE_T), VALUE, INTENT(IN) :: zAxis_n
    REAL(C_DOUBLE), INTENT(IN) :: zAxis(zAxis_n)
    INTEGER(C_INT), INTENT(OUT) :: ierr
    INTEGER(C_INT) :: ans
  END FUNCTION gmshModelOccAddWedge
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

! Add a torus in the OpenCASCADE CAD representation, defined by its center
! (`x', `y', `z') and its 2 radii `r' and `r2'. If `tag' is positive, set the
! tag explicitly; otherwise a new tag is selected automatically. The optional
! argument `angle' defines the angular opening (from 0 to 2*Pi). If a vector
! `zAxis' of size 3 is provided, use it to define the z-axis. Return the tag
! of the torus.
!
! GMSH_API int gmshModelOccAddTorus(
!   const double x,
!   const double y,
!   const double z,
!   const double r1,
!   const double r2,
!   const int tag,
!   const double angle,
!   const double * zAxis,
!   const size_t zAxis_n,
!   int * ierr);

INTERFACE
  FUNCTION gmshModelOccAddTorus(x, y, z, r1, r2, tag, angle, zAxis, &
                                zAxis_n, ierr) RESULT(ans) &
    BIND(C, NAME="gmshModelOccAddTorus")
    IMPORT
    INTEGER(C_INT), VALUE, INTENT(IN) :: tag
    REAL(C_DOUBLE), VALUE, INTENT(IN) :: x, y, z, r1, r2, angle
    INTEGER(C_SIZE_T), VALUE, INTENT(IN) :: zAxis_n
    REAL(C_DOUBLE), INTENT(IN) :: zAxis(zAxis_n)
    INTEGER(C_INT), INTENT(OUT) :: ierr
    INTEGER(C_INT) :: ans
  END FUNCTION gmshModelOccAddTorus
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

! Add a volume (if the optional argument `makeSolid' is set) or surfaces in
! the OpenCASCADE CAD representation, defined through the open or closed wires
! `wireTags'. If `tag' is positive, set the tag explicitly; otherwise a new
! tag is selected automatically. The new entities are returned in `outDimTags'
! as a vector of (dim, tag) pairs. If the optional argument `makeRuled' is
! set, the surfaces created on the boundary are forced to be ruled surfaces.
! If `maxDegree' is positive, set the maximal degree of resulting surface. The
! optional argument `continuity' specifies the continuity of the resulting
! shape ("C0", "G1", "C1", "G2", "C2", "C3", "CN"). The optional argument
! `parametrization' sets the parametrization type ("ChordLength",
! "Centripetal", "IsoParametric"). The optional argument `smoothing'
! determines if smoothing is applied.
!
! GMSH_API void gmshModelOccAddThruSections(
!   const int * wireTags,
!   const size_t wireTags_n,
!   int ** outDimTags,
!   size_t * outDimTags_n,
!   const int tag,
!   const int makeSolid,
!   const int makeRuled,
!   const int maxDegree,
!   const char * continuity,
!   const char * parametrization,
!   const int smoothing,
!   int * ierr);

INTERFACE
  SUBROUTINE gmshModelOccAddThruSections( &
    wireTags, wireTags_n, outDimTags, outDimTags_n, tag, makeSolid, &
    makeRuled, maxDegree, continuity, parametrization, smoothing, ierr) &
    BIND(C, NAME="gmshModelOccAddThruSections")
    IMPORT
    INTEGER(C_SIZE_T), VALUE, INTENT(IN) :: wireTags_n
    INTEGER(C_SIZE_T), INTENT(OUT) :: outDimTags_n
    INTEGER(C_INT), INTENT(IN) :: wireTags(wireTags_n)
    TYPE(C_PTR), INTENT(IN) :: outDimTags
    INTEGER(C_INT), VALUE, INTENT(IN) :: tag, makeSolid, makeRuled, maxDegree
    TYPE(C_PTR), VALUE, INTENT(IN) :: continuity, parametrization
    INTEGER(C_INT), VALUE, INTENT(IN) :: smoothing
    INTEGER(C_INT), INTENT(OUT) :: ierr
  END SUBROUTINE gmshModelOccAddThruSections
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

! Add a hollowed volume in the OpenCASCADE CAD representation, built from an
! initial volume `volumeTag' and a set of faces from this volume
! `excludeSurfaceTags', which are to be removed. The remaining faces of the
! volume become the walls of the hollowed solid, with thickness `offset'. If
! `tag' is positive, set the tag explicitly; otherwise a new tag is selected
! automatically.
!
! GMSH_API void gmshModelOccAddThickSolid(&
! const int volumeTag,
! int *excludeSurfaceTags, size_t excludeSurfaceTags_n,
! const double offset,
! int **outDimTags, size_t *outDimTags_n,
! const int tag,
! int *ierr);

INTERFACE
  SUBROUTINE gmshModelOccAddThickSolid( &
    volumeTag, excludeSurfaceTags, excludeSurfaceTags_n, offset, &
    outDimTags, outDimTags_n, tag, ierr) &
    BIND(C, NAME="gmshModelOccAddThickSolid")
    IMPORT
    INTEGER(C_SIZE_T), VALUE, INTENT(IN) :: excludeSurfaceTags_n
    INTEGER(C_SIZE_T), INTENT(OUT) :: outDimTags_n
    INTEGER(C_INT), INTENT(IN) :: excludeSurfaceTags(excludeSurfaceTags_n)
    TYPE(C_PTR), INTENT(IN) :: outDimTags
    INTEGER(C_INT), VALUE, INTENT(IN) :: volumeTag, tag
    REAL(C_DOUBLE), VALUE, INTENT(IN) :: offset
    INTEGER(C_INT), INTENT(OUT) :: ierr
  END SUBROUTINE gmshModelOccAddThickSolid
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

! Extrude the entities `dimTags' in the OpenCASCADE CAD representation, using
! a translation along (`dx', `dy', `dz'). Return extruded entities in
! `outDimTags'. If `numElements' is not empty, also extrude the mesh: the
! entries in `numElements' give the number of elements in each layer. If
! `height' is not empty, it provides the (cumulative) height of the different
! layers, normalized to 1. If `recombine' is set, recombine the mesh in the
! layers.
!
! GMSH_API void gmshModelOccExtrude(int *dimTags, size_t dimTags_n,
!                                   const double dx,
!                                   const double dy,
!                                   const double dz,
!                                   int **outDimTags, size_t *outDimTags_n,
!                                   int *numElements, size_t numElements_n,
!                                   double *heights, size_t heights_n,
!                                   const int recombine,
!                                   int *ierr);

INTERFACE
  SUBROUTINE gmshModelOccExtrude( &
    dimTags, dimTags_n, dx, dy, dz, outDimTags, outDimTags_n, &
    numElements, numElements_n, heights, heights_n, &
    recombine, ierr) &
    BIND(C, NAME="gmshModelOccExtrude")
    IMPORT
    INTEGER(C_SIZE_T), VALUE, INTENT(IN) :: dimTags_n, heights_n, &
                                            numElements_n
    INTEGER(C_SIZE_T), INTENT(OUT) :: outDimTags_n
    INTEGER(C_INT), INTENT(IN) :: dimTags(dimTags_n), &
                                  numElements(numElements_n)
    TYPE(C_PTR), INTENT(IN) :: outDimTags
    INTEGER(C_INT), VALUE, INTENT(IN) :: recombine
    REAL(C_DOUBLE), VALUE, INTENT(IN) :: dx, dy, dz
    REAL(C_DOUBLE), INTENT(IN) :: heights(heights_n)
    INTEGER(C_INT), INTENT(OUT) :: ierr
  END SUBROUTINE gmshModelOccExtrude
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

! Extrude the entities `dimTags' in the OpenCASCADE CAD representation, using
! a rotation of `angle' radians around the axis of revolution defined by the
! point (`x', `y', `z') and the direction (`ax', `ay', `az'). Return extruded
! entities in `outDimTags'. If `numElements' is not empty, also extrude the
! mesh: the entries in `numElements' give the number of elements in each
! layer. If `height' is not empty, it provides the (cumulative) height of the
! different layers, normalized to 1. When the mesh is extruded the angle
! should be strictly smaller than 2*Pi. If `recombine' is set, recombine the
! mesh in the layers.
!
! GMSH_API void gmshModelOccRevolve(int *dimTags, size_t dimTags_n,
!                                   const double x,
!                                   const double y,
!                                   const double z,
!                                   const double ax,
!                                   const double ay,
!                                   const double az,
!                                   const double angle,
!                                   int **outDimTags, size_t *outDimTags_n,
!                                   int *numElements, size_t numElements_n,
!                                   double *heights, size_t heights_n,
!                                   const int recombine,
!                                   int *ierr);

INTERFACE
  SUBROUTINE gmshModelOccRevolve( &
    dimTags, dimTags_n, x, y, z, ax, ay, az, &
    angle, outDimTags, outDimTags_n, numElements, numElements_n, &
    heights, heights_n, recombine, ierr) &
    BIND(C, NAME="gmshModelOccRevolve")
    IMPORT
    INTEGER(C_SIZE_T), VALUE, INTENT(IN) :: dimTags_n, heights_n, &
                                            numElements_n
    INTEGER(C_SIZE_T), INTENT(OUT) :: outDimTags_n
    INTEGER(C_INT), INTENT(IN) :: dimTags(dimTags_n), &
                                  numElements(numElements_n)
    TYPE(C_PTR), INTENT(IN) :: outDimTags
    INTEGER(C_INT), VALUE, INTENT(IN) :: recombine
    REAL(C_DOUBLE), VALUE, INTENT(IN) :: x, y, z, ax, ay, az, angle
    REAL(C_DOUBLE), INTENT(IN) :: heights(heights_n)
    INTEGER(C_INT), INTENT(OUT) :: ierr
  END SUBROUTINE gmshModelOccRevolve
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

! Add a pipe in the OpenCASCADE CAD representation, by extruding the entities
! `dimTags' (given as a vector of (dim, tag) pairs) along the wire `wireTag'.
! The type of sweep can be specified with `trihedron' (possible values:
! "DiscreteTrihedron", "CorrectedFrenet", "Fixed", "Frenet", "ConstantNormal",
! "Darboux", "GuideAC", "GuidePlan", "GuideACWithContact",
! "GuidePlanWithContact"). If `trihedron' is not provided, "DiscreteTrihedron"
! is assumed. Return the pipe in `outDimTags', as for `extrude': for each
! entity, the entity at the end of the wire, the swept entity and the lateral
! entities (if `Geometry.ExtrudeReturnLateralEntities' is set). For a curve or
! a point along a wire of several curves, only the swept entities are
! returned. If the `numElements' vector is not empty, also extrude the mesh:
! the entries in `numElements' give the number of elements in each layer, the
! layers being measured along the length of the wire. If the `height' vector
! is not empty, it provides the (cumulative) height of the different layers,
! normalized to 1. If `recombine' is set, recombine the mesh in the layers.
! The mesh can only be extruded if the profile is at the start of the wire.
!
! GMSH_API void gmshModelOccAddPipe(
!   const int * dimTags,
!   const size_t dimTags_n,
!   const int wireTag,
!   int ** outDimTags,
!   size_t * outDimTags_n,
!   const char * trihedron,
!   const int * numElements,
!   const size_t numElements_n,
!   const double * heights,
!   const size_t heights_n,
!   const int recombine,
!   int * ierr);

INTERFACE
  SUBROUTINE gmshModelOccAddPipe( &
    dimTags, dimTags_n, wireTag, outDimTags, outDimTags_n, &
    trihedron, numElements, numElements_n, heights, heights_n, &
    recombine, ierr) BIND(C, NAME="gmshModelOccAddPipe")
    IMPORT
    INTEGER(C_SIZE_T), VALUE, INTENT(IN) :: dimTags_n
    INTEGER(C_INT), INTENT(IN) :: dimTags(dimTags_n)
    INTEGER(C_INT), VALUE, INTENT(IN) :: wireTag
    TYPE(C_PTR), INTENT(IN) :: outDimTags
    INTEGER(C_SIZE_T), INTENT(OUT) :: outDimTags_n
    TYPE(C_PTR), VALUE, INTENT(IN) :: trihedron
    INTEGER(C_SIZE_T), VALUE, INTENT(IN) :: numElements_n, heights_n
    INTEGER(C_INT), INTENT(IN) :: numElements(numElements_n)
    REAL(C_DOUBLE), INTENT(IN) :: heights(heights_n)
    INTEGER(C_INT), VALUE, INTENT(IN) :: recombine
    INTEGER(C_INT), INTENT(OUT) :: ierr
  END SUBROUTINE gmshModelOccAddPipe
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

! Fillet the volumes `volumeTags' on the curves `curveTags' with radii
! `radii'. The `radii' vector can either contain a single radius, as many
! radii as `curveTags', or twice as many as `curveTags' (in which case
! different radii are provided for the begin and end points of the curves).
! Return the filleted entities in `outDimTags'. Remove the original volume if
! `removeVolume' is set.
!
! GMSH_API void gmshModelOccFillet(int *volumeTags, size_t volumeTags_n,
!                                  int *curveTags, size_t curveTags_n,
!                                  double *radii, size_t radii_n,
!                                  int **outDimTags, size_t *outDimTags_n,
!                                  const int removeVolume,
!                                  int *ierr);

INTERFACE
  SUBROUTINE gmshModelOccFillet( &
    volumeTags, volumeTags_n, curveTags, curveTags_n, radii, &
    radii_n, outDimTags, outDimTags_n, removeVolume, ierr) &
    BIND(C, NAME="gmshModelOccFillet")
    IMPORT
    INTEGER(C_SIZE_T), VALUE, INTENT(IN) :: volumeTags_n, &
                                            curveTags_n, radii_n
    INTEGER(C_INT), INTENT(IN) :: volumeTags(volumeTags_n)
    INTEGER(C_INT), INTENT(IN) :: curveTags(curveTags_n)
    REAL(C_DOUBLE), INTENT(IN) :: radii(radii_n)
    TYPE(C_PTR), INTENT(IN) :: outDimTags
    INTEGER(C_SIZE_T), INTENT(OUT) :: outDimTags_n
    INTEGER(C_INT), VALUE, INTENT(IN) :: removeVolume
    INTEGER(C_INT), INTENT(OUT) :: ierr
  END SUBROUTINE gmshModelOccFillet
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

! Chamfer the volumes `volumeTags' on the curves `curveTags' with distances
! `distances' measured on surfaces `surfaceTags'. The `distances' vector can
! either contain a single distance, as many distances as `curveTags' and
! `surfaceTags', or twice as many as `curveTags' and `surfaceTags' (in which
! case the first in each pair is measured on the corresponding surface in
! `surfaceTags', the other on the other adjacent surface). Return the
! chamfered entities in `outDimTags'. Remove the original volume if
! `removeVolume' is set.
!
! GMSH_API void gmshModelOccChamfer(int *volumeTags, size_t volumeTags_n,
!                                   int *curveTags, size_t curveTags_n,
!                                   int *surfaceTags, size_t surfaceTags_n,
!                                   double *distances, size_t distances_n,
!                                   int **outDimTags, size_t *outDimTags_n,
!                                   const int removeVolume,
!                                   int *ierr);

INTERFACE
  SUBROUTINE gmshModelOccChamfer( &
    volumeTags, volumeTags_n, curveTags, curveTags_n, surfaceTags, &
    surfaceTags_n, distances, distances_n, outDimTags, &
    outDimTags_n, removeVolume, ierr) &
    BIND(C, NAME="gmshModelOccChamfer")
    IMPORT
    INTEGER(C_SIZE_T), VALUE, INTENT(IN) :: volumeTags_n
    INTEGER(C_INT), INTENT(IN) :: volumeTags(volumeTags_n)
    INTEGER(C_SIZE_T), VALUE, INTENT(IN) :: curveTags_n
    INTEGER(C_INT), INTENT(IN) :: curveTags(curveTags_n)
    INTEGER(C_SIZE_T), VALUE, INTENT(IN) :: surfaceTags_n
    INTEGER(C_INT), INTENT(IN) :: surfaceTags(surfaceTags_n)
    INTEGER(C_SIZE_T), VALUE, INTENT(IN) :: distances_n
    REAL(C_DOUBLE), INTENT(IN) :: distances(distances_n)
    TYPE(C_PTR), INTENT(IN) :: outDimTags
    INTEGER(C_SIZE_T), INTENT(OUT) :: outDimTags_n
    INTEGER(C_INT), VALUE, INTENT(IN) :: removeVolume
    INTEGER(C_INT), INTENT(OUT) :: ierr
  END SUBROUTINE gmshModelOccChamfer
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

! Compute the boolean union (the fusion) of the entities `objectDimTags' and
! `toolDimTags' in the OpenCASCADE CAD representation. Return the resulting
! entities in `outDimTags'. If `tag' is positive, try to set the tag
! explicitly (only valid if the boolean operation results in a single
! entity). Remove the object if `removeObject' is set. Remove the tool if
! `removeTool' is set.
!
! GMSH_API void gmshModelOccFuse(int *objectDimTags, size_t objectDimTags_n,
! int *toolDimTags, size_t toolDimTags_n,
! int **outDimTags, size_t *outDimTags_n,
! int ***outDimTagsMap, size_t **outDimTagsMap_n, size_t *outDimTagsMap_nn,
! const int tag,
! const int removeObject,
! const int removeTool,
! int *ierr);

INTERFACE
  SUBROUTINE gmshModelOccFuse( &
    objectDimTags, objectDimTags_n, toolDimTags, toolDimTags_n, &
    outDimTags, outDimTags_n, outDimTagsMap, outDimTagsMap_n, &
    outDimTagsMap_nn, tag, removeObject, removeTool, ierr) &
    BIND(C, NAME="gmshModelOccFuse")
    IMPORT
    INTEGER(C_SIZE_T), VALUE, INTENT(IN) :: objectDimTags_n
    INTEGER(C_INT), INTENT(IN) :: objectDimTags(objectDimTags_n)
    INTEGER(C_SIZE_T), VALUE, INTENT(IN) :: toolDimTags_n
    INTEGER(C_INT), INTENT(IN) :: toolDimTags(toolDimTags_n)
    TYPE(C_PTR), INTENT(IN) :: outDimTags
    INTEGER(C_INT), INTENT(OUT) :: outDimTags_n
    TYPE(C_PTR), INTENT(IN) :: outDimTagsMap
    TYPE(C_PTR), INTENT(IN) :: outDimTagsMap_n
    INTEGER(C_SIZE_T), INTENT(OUT) :: outDimTagsMap_nn
    INTEGER(C_INT), VALUE, INTENT(IN) :: tag
    INTEGER(C_INT), VALUE, INTENT(IN) :: removeObject
    INTEGER(C_INT), VALUE, INTENT(IN) :: removeTool
    INTEGER(C_INT), INTENT(OUT) :: ierr
  END SUBROUTINE gmshModelOccFuse
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

! Compute the boolean intersection (the common parts) of the entities
! `objectDimTags' and `toolDimTags' in the OpenCASCADE CAD representation.
! Return the resulting entities in `outDimTags'. If `tag' is positive, try to
! set the tag explicitly (only valid if the boolean operation results in a
! single entity). Remove the object if `removeObject' is set. Remove the tool
! if `removeTool' is set.
!
! GMSH_API void gmshModelOccIntersect(
! int *objectDimTags, size_t objectDimTags_n,
! int *toolDimTags, size_t toolDimTags_n,
! int **outDimTags, size_t *outDimTags_n,
! int ***outDimTagsMap, size_t **outDimTagsMap_n, size_t *outDimTagsMap_nn,
! const int tag,
! const int removeObject,
! const int removeTool,
! int *ierr);

INTERFACE
  SUBROUTINE gmshModelOccIntersect( &
    objectDimTags, objectDimTags_n, toolDimTags, toolDimTags_n, &
    outDimTags, outDimTags_n, outDimTagsMap, &
    outDimTagsMap_n, outDimTagsMap_nn, tag, removeObject, removeTool, &
    ierr) BIND(C, NAME="gmshModelOccIntersect")
    IMPORT
    INTEGER(C_SIZE_T), VALUE, INTENT(IN) :: objectDimTags_n
    INTEGER(C_INT), INTENT(IN) :: objectDimTags(objectDimTags_n)
    INTEGER(C_SIZE_T), VALUE, INTENT(IN) :: toolDimTags_n
    INTEGER(C_INT), INTENT(IN) :: toolDimTags(toolDimTags_n)
    TYPE(C_PTR), INTENT(IN) :: outDimTags
    INTEGER(C_INT), INTENT(OUT) :: outDimTags_n
    TYPE(C_PTR), INTENT(IN) :: outDimTagsMap
    TYPE(C_PTR), INTENT(IN) :: outDimTagsMap_n
    INTEGER(C_SIZE_T), INTENT(OUT) :: outDimTagsMap_nn
    INTEGER(C_INT), VALUE, INTENT(IN) :: tag
    INTEGER(C_INT), VALUE, INTENT(IN) :: removeObject
    INTEGER(C_INT), VALUE, INTENT(IN) :: removeTool
    INTEGER(C_INT), INTENT(OUT) :: ierr
  END SUBROUTINE gmshModelOccIntersect
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

! Compute the boolean difference between the entities `objectDimTags' and
! `toolDimTags' in the OpenCASCADE CAD representation. Return the resulting
! entities in `outDimTags'. If `tag' is positive, try to set the tag
! explicitly (only valid if the boolean operation results in a single
! entity). Remove the object if `removeObject' is set. Remove the tool if
! `removeTool' is set.
!
! GMSH_API void gmshModelOccCut(int *objectDimTags, size_t objectDimTags_n,
! int *toolDimTags, size_t toolDimTags_n,
! int **outDimTags, size_t *outDimTags_n,
! int ***outDimTagsMap, size_t **outDimTagsMap_n, size_t *outDimTagsMap_nn,
! const int tag,
! const int removeObject,
! const int removeTool,
! int *ierr);

INTERFACE
  SUBROUTINE gmshModelOccCut( &
    objectDimTags, objectDimTags_n, toolDimTags, toolDimTags_n, &
    outDimTags, outDimTags_n, outDimTagsMap, outDimTagsMap_n, &
    outDimTagsMap_nn, tag, removeObject, removeTool, ierr) &
    BIND(C, NAME="gmshModelOccCut")
    IMPORT
    INTEGER(C_SIZE_T), VALUE, INTENT(IN) :: objectDimTags_n
    INTEGER(C_INT), INTENT(IN) :: objectDimTags(objectDimTags_n)
    INTEGER(C_SIZE_T), VALUE, INTENT(IN) :: toolDimTags_n
    INTEGER(C_INT), INTENT(IN) :: toolDimTags(toolDimTags_n)
    TYPE(C_PTR), INTENT(IN) :: outDimTags
    INTEGER(C_INT), INTENT(OUT) :: outDimTags_n
    TYPE(C_PTR), INTENT(IN) :: outDimTagsMap
    TYPE(C_PTR), INTENT(IN) :: outDimTagsMap_n
    INTEGER(C_SIZE_T), INTENT(OUT) :: outDimTagsMap_nn
    INTEGER(C_INT), VALUE, INTENT(IN) :: tag
    INTEGER(C_INT), VALUE, INTENT(IN) :: removeObject
    INTEGER(C_INT), VALUE, INTENT(IN) :: removeTool
    INTEGER(C_INT), INTENT(OUT) :: ierr
  END SUBROUTINE gmshModelOccCut
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

! Compute the boolean fragments (general fuse) resulting from the
! intersection of the entities `objectDimTags' and `toolDimTags' in the
! OpenCASCADE CAD representation, making all iterfaces conformal. When
! applied to entities of different dimensions, the lower dimensional entities
! will be automatically embedded in the higher dimensional entities if they
! are not on their boundary. Return the resulting entities in `outDimTags'.
! If `tag' is positive, try to set the tag explicitly (only valid if the
! boolean operation results in a single entity). Remove the object if
! `removeObject' is set. Remove the tool if `removeTool' is set.
!
! GMSH_API void gmshModelOccFragment(
! int *objectDimTags, size_t objectDimTags_n,
! int *toolDimTags, size_t toolDimTags_n,
! int **outDimTags, size_t *outDimTags_n,
! int ***outDimTagsMap, size_t **outDimTagsMap_n, size_t *outDimTagsMap_nn,
! const int tag,
! const int removeObject,
! const int removeTool,
! int *ierr);

INTERFACE
  SUBROUTINE gmshModelOccFragment( &
    objectDimTags, objectDimTags_n, toolDimTags, toolDimTags_n, &
    outDimTags, outDimTags_n, outDimTagsMap, outDimTagsMap_n, &
    outDimTagsMap_nn, tag, removeObject, removeTool, ierr) &
    BIND(C, NAME="gmshModelOccFragment")
    IMPORT
    INTEGER(C_SIZE_T), VALUE, INTENT(IN) :: objectDimTags_n
    INTEGER(C_INT), INTENT(IN) :: objectDimTags(objectDimTags_n)
    INTEGER(C_SIZE_T), VALUE, INTENT(IN) :: toolDimTags_n
    INTEGER(C_INT), INTENT(IN) :: toolDimTags(toolDimTags_n)
    TYPE(C_PTR), INTENT(IN) :: outDimTags
    INTEGER(C_INT), INTENT(OUT) :: outDimTags_n
    TYPE(C_PTR), INTENT(IN) :: outDimTagsMap
    TYPE(C_PTR), INTENT(IN) :: outDimTagsMap_n
    INTEGER(C_SIZE_T), INTENT(OUT) :: outDimTagsMap_nn
    INTEGER(C_INT), VALUE, INTENT(IN) :: tag
    INTEGER(C_INT), VALUE, INTENT(IN) :: removeObject
    INTEGER(C_INT), VALUE, INTENT(IN) :: removeTool
    INTEGER(C_INT), INTENT(OUT) :: ierr
  END SUBROUTINE gmshModelOccFragment
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

! /* Translate the entities `dimTags' in the OpenCASCADE CAD representation
!  * along (`dx', `dy', `dz'). */
! GMSH_API void gmshModelOccTranslate(int *dimTags, size_t dimTags_n,
!                                     const double dx,
!                                     const double dy,
!                                     const double dz,
!                                     int *ierr);

INTERFACE
  SUBROUTINE gmshModelOccTranslate( &
    dimTags, dimTags_n, dx, dy, dz, ierr) &
    BIND(C, NAME="gmshModelOccTranslate")
    IMPORT
    INTEGER(C_SIZE_T), VALUE, INTENT(IN) :: dimTags_n
    INTEGER(C_INT), INTENT(IN) :: dimTags(dimTags_n)
    REAL(C_DOUBLE), VALUE, INTENT(IN) :: dx, dy, dz
    INTEGER(C_INT), INTENT(OUT) :: ierr
  END SUBROUTINE gmshModelOccTranslate
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

! Rotate the entities `dimTags' in the OpenCASCADE CAD representation by
! `angle' radians around the axis of revolution defined by the point (`x',
! `y', `z') and the direction (`ax', `ay', `az').
!
! GMSH_API void gmshModelOccRotate(int *dimTags, size_t dimTags_n,
!                                  const double x,
!                                  const double y,
!                                  const double z,
!                                  const double ax,
!                                  const double ay,
!                                  const double az,
!                                  const double angle,
!                                  int *ierr);

INTERFACE
  SUBROUTINE gmshModelOccRotate( &
    dimTags, dimTags_n, x, y, z, ax, ay, az, angle, ierr) &
    BIND(C, NAME="gmshModelOccRotate")
    IMPORT
    INTEGER(C_SIZE_T), VALUE, INTENT(IN) :: dimTags_n
    INTEGER(C_INT), INTENT(IN) :: dimTags(dimTags_n)
    REAL(C_DOUBLE), VALUE, INTENT(IN) :: x, y, z, ax, ay, az, angle
    INTEGER(C_INT), INTENT(OUT) :: ierr
  END SUBROUTINE gmshModelOccRotate
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

! Scale the entities `dimTags' in the OpenCASCADE CAD representation by
!  * factors `a', `b' and `c' along the three coordinate axes; use (`x', `y',
!  * `z') as the center of the homothetic transformation. */
!
! GMSH_API void gmshModelOccDilate(int *dimTags, size_t dimTags_n,
!                                  const double x,
!                                  const double y,
!                                  const double z,
!                                  const double a,
!                                  const double b,
!                                  const double c,
!                                  int *ierr);

INTERFACE
  SUBROUTINE gmshModelOccDilate( &
    dimTags, dimTags_n, x, y, z, a, b, c, ierr) &
    BIND(C, NAME="gmshModelOccDilate")
    IMPORT
    INTEGER(C_SIZE_T), VALUE, INTENT(IN) :: dimTags_n
    INTEGER(C_INT), INTENT(IN) :: dimTags(dimTags_n)
    REAL(C_DOUBLE), VALUE, INTENT(IN) :: x, y, z, a, b, c
    INTEGER(C_INT), INTENT(OUT) :: ierr
  END SUBROUTINE gmshModelOccDilate
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

! Mirror the entities `dimTags' in the OpenCASCADE CAD representation, with
! respect to the plane of equation `a' * x + `b' * y + `c' * z + `d' = 0.
!
! GMSH_API void gmshModelOccMirror(int *dimTags, size_t dimTags_n,
!                                  const double a,
!                                  const double b,
!                                  const double c,
!                                  const double d,
!                                  int *ierr);

INTERFACE
  SUBROUTINE gmshModelOccMirror( &
    dimTags, dimTags_n, a, b, c, d, ierr) &
    BIND(C, NAME="gmshModelOccMirror")
    IMPORT
    INTEGER(C_SIZE_T), VALUE, INTENT(IN) :: dimTags_n
    INTEGER(C_INT), INTENT(IN) :: dimTags(dimTags_n)
    REAL(C_DOUBLE), VALUE, INTENT(IN) :: a, b, c, d
    INTEGER(C_INT), INTENT(OUT) :: ierr
  END SUBROUTINE gmshModelOccMirror
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

! Mirror the entities `dimTags' in the OpenCASCADE CAD representation, with
! respect to the plane of equation `a' * x + `b' * y + `c' * z + `d' = 0.
! (This is a synonym for `mirror', which will be deprecated in a future
! release.) */
!
! GMSH_API void gmshModelOccSymmetrize(int *dimTags, size_t dimTags_n,
!                                      const double a,
!                                      const double b,
!                                      const double c,
!                                      const double d,
!                                      int *ierr);

INTERFACE
  SUBROUTINE gmshModelOccSymmetrize( &
    dimTags, dimTags_n, a, b, c, d, ierr) &
    BIND(C, NAME="gmshModelOccSymmetrize")
    IMPORT
    INTEGER(C_SIZE_T), VALUE, INTENT(IN) :: dimTags_n
    INTEGER(C_INT), INTENT(IN) :: dimTags(dimTags_n)
    REAL(C_DOUBLE), VALUE, INTENT(IN) :: a, b, c, d
    INTEGER(C_INT), INTENT(OUT) :: ierr
  END SUBROUTINE gmshModelOccSymmetrize
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

! Apply a general affine transformation matrix `affineTransform' (16 entries
! of a 4x4 matrix, by row; only the 12 first can be provided for convenience)
! to the entities `dimTags' (given as a vector of (dim, tag) pairs) in the
! OpenCASCADE CAD representation.
!
! GMSH_API void gmshModelOccAffineTransform(
!   const int * dimTags,
!   const size_t dimTags_n,
!   const double * affineTransform,
!   const size_t affineTransform_n,
!   int * ierr);

INTERFACE
  SUBROUTINE gmshModelOccAffineTransform( &
    dimTags, dimTags_n, affineTransform, affineTransform_n, ierr) &
    BIND(C, NAME="gmshModelOccAffineTransform")
    IMPORT
    INTEGER(C_SIZE_T), VALUE, INTENT(IN) :: dimTags_n
    INTEGER(C_INT), INTENT(IN) :: dimTags(dimTags_n)
    INTEGER(C_SIZE_T), VALUE, INTENT(IN) :: affineTransform_n
    REAL(C_DOUBLE), INTENT(IN) :: affineTransform(affineTransform_n)
    INTEGER(C_INT), INTENT(OUT) :: ierr
  END SUBROUTINE gmshModelOccAffineTransform
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

! Copy the entities `dimTags' in the OpenCASCADE CAD representation; the new
! entities are returned in `outDimTags'.
!
! GMSH_API void gmshModelOccCopy(int *dimTags, size_t dimTags_n,
!                                int **outDimTags, size_t *outDimTags_n,
!                                int *ierr);

INTERFACE
  SUBROUTINE gmshModelOccCopy( &
    dimTags, dimTags_n, outDimTags, outDimTags_n, ierr) &
    BIND(C, NAME="gmshModelOccCopy")
    IMPORT
    INTEGER(C_SIZE_T), VALUE, INTENT(IN) :: dimTags_n
    INTEGER(C_INT), INTENT(IN) :: dimTags(dimTags_n)
    INTEGER(C_SIZE_T), INTENT(OUT) :: outDimTags_n
    TYPE(C_PTR), INTENT(IN) :: outDimTags
    INTEGER(C_INT), INTENT(OUT) :: ierr
  END SUBROUTINE gmshModelOccCopy
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

! Remove the entities `dimTags' in the OpenCASCADE CAD representation. If
! `recursive' is true, remove all the entities on their boundaries, down to
! dimension 0.
!
! GMSH_API void gmshModelOccRemove(int *dimTags, size_t dimTags_n,
!                                  const int recursive,
!                                  int *ierr);

INTERFACE
  SUBROUTINE gmshModelOccRemove(dimTags, dimTags_n, RECURSIVE, ierr) &
    BIND(C, NAME="gmshModelOccRemove")
    IMPORT
    INTEGER(C_SIZE_T), VALUE, INTENT(IN) :: dimTags_n
    INTEGER(C_INT), INTENT(IN) :: dimTags(dimTags_n)
    INTEGER(C_INT), VALUE, INTENT(IN) :: RECURSIVE
    INTEGER(C_INT), INTENT(OUT) :: ierr
  END SUBROUTINE gmshModelOccRemove
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

! Remove all duplicate entities in the OpenCASCADE CAD representation
! (different entities at the same geometrical location) after intersecting
! (using boolean fragments) all highest dimensional entities.
!
! GMSH_API void gmshModelOccRemoveAllDuplicates(int *ierr);

INTERFACE
  SUBROUTINE gmshModelOccRemoveAllDuplicates(ierr) &
    BIND(C, NAME="gmshModelOccRemoveAllDuplicates")
    IMPORT
    INTEGER(C_INT), INTENT(OUT) :: ierr
  END SUBROUTINE gmshModelOccRemoveAllDuplicates
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

! Apply various healing procedures to the entities `dimTags' (given as a
! vector of (dim, tag) pairs), or to all the entities in the model if
! `dimTags' is empty, in the OpenCASCADE CAD representation: recompute the
! tolerances to the smallest ones the geometry needs (if `fixTolerances' is
! set), fix the degenerated curves and surfaces, the small curves and the
! small surfaces, sew the surfaces sharing geometrically identical curves
! (with tolerance `tolerance'), and make volumes from the closed shells of
! surfaces bounding no volume. The entities are healed together, the changes
! applied to the rest of the model, and the entities keep their tag unless
! they are removed or merged. Return the healed entities in `outDimTags'.
!
! GMSH_API void gmshModelOccHealShapes(
!   int ** outDimTags,
!   size_t * outDimTags_n,
!   const int * dimTags,
!   const size_t dimTags_n,
!   const double tolerance,
!   const int fixDegenerated,
!   const int fixSmallEdges,
!   const int fixSmallFaces,
!   const int sewFaces,
!   const int makeSolids,
!   const int fixTolerances,
!   int * ierr);

INTERFACE
  SUBROUTINE gmshModelOccHealShapes( &
    outDimTags, outDimTags_n, dimTags, dimTags_n, tolerance, &
    fixDegenerated, fixSmallEdges, fixSmallFaces, &
    sewFaces, makeSolids, fixTolerances, ierr) &
    BIND(C, NAME="gmshModelOccHealShapes")
    IMPORT
    TYPE(C_PTR), INTENT(IN) :: outDimTags
    INTEGER(C_SIZE_T), INTENT(OUT) :: outDimTags_n
    INTEGER(C_SIZE_T), VALUE, INTENT(IN) :: dimTags_n
    INTEGER(C_INT), INTENT(IN) :: dimTags(dimTags_n)
    REAL(C_DOUBLE), VALUE, INTENT(IN) :: tolerance
    INTEGER(C_INT), VALUE, INTENT(IN) :: fixDegenerated, &
                                         fixSmallEdges, fixSmallFaces, &
                                         sewFaces, makeSolids, fixTolerances
    INTEGER(C_INT), INTENT(OUT) :: ierr
  END SUBROUTINE gmshModelOccHealShapes
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

! Import BREP, STEP or IGES shapes from the file `fileName' in the
! OpenCASCADE CAD representation. The imported entities are returned in
! `outDimTags'. If the optional argument `highestDimOnly' is set, only import
! the highest dimensional entities in the file. The optional argument
! `format' can be used to force the format of the file (currently "brep",
! "step" or "iges")
!
! GMSH_API void gmshModelOccImportShapes(
! const char *fileName,
! int **outDimTags, size_t *outDimTags_n,
! const int highestDimOnly,
! const char *format,
! int *ierr);

INTERFACE
  SUBROUTINE gmshModelOccImportShapes( &
    fileName, outDimTags, outDimTags_n, highestDimOnly, FORMAT, ierr) &
    BIND(C, NAME="gmshModelOccImportShapes")
    IMPORT
    TYPE(C_PTR), VALUE, INTENT(IN) :: fileName
    TYPE(C_PTR), INTENT(IN) :: outDimTags
    INTEGER(C_SIZE_T), INTENT(OUT) :: outDimTags_n
    INTEGER(C_INT), VALUE, INTENT(IN) :: highestDimOnly
    TYPE(C_PTR), VALUE, INTENT(IN) :: FORMAT
    INTEGER(C_INT), INTENT(OUT) :: ierr
  END SUBROUTINE gmshModelOccImportShapes
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

! Imports an OpenCASCADE `shape' by providing a pointer to a native
! OpenCASCADE `TopoDS_Shape' object (passed as a pointer to void). The
! imported entities are returned in `outDimTags'. If the optional argument
! `highestDimOnly' is set, only import the highest dimensional entities in
! `shape'. For C and C++ only. Warning: this function is unsafe, as providing
!  * an invalid pointer will lead to undefined behavior.
!
! GMSH_API void gmshModelOccImportShapesNativePointer(const void *shape,
! int **outDimTags, size_t *outDimTags_n,
! const int highestDimOnly,
! int *ierr);

INTERFACE
  SUBROUTINE gmshModelOccImportShapesNativePointer( &
    shape, outDimTags, outDimTags_n, highestDimOnly, ierr) &
    BIND(C, NAME="gmshModelOccImportShapesNativePointer")
    IMPORT
    TYPE(C_PTR), INTENT(IN) :: shape
    TYPE(C_PTR), INTENT(IN) :: outDimTags
    INTEGER(C_SIZE_T), INTENT(OUT) :: outDimTags_n
    INTEGER(C_INT), VALUE, INTENT(IN) :: highestDimOnly
    INTEGER(C_INT), INTENT(OUT) :: ierr
  END SUBROUTINE gmshModelOccImportShapesNativePointer
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

! Get all the OpenCASCADE entities. If `dim' is >= 0, return only the
! entities of the specified dimension (e.g. points if `dim' == 0). The
! entities are returned as a vector of (dim, tag) integer pairs.
!
! GMSH_API void gmshModelOccGetEntities(int **dimTags, size_t *dimTags_n,
!                                       const int dim,
!                                       int *ierr);

INTERFACE
  SUBROUTINE gmshModelOccGetEntities( &
    dimTags, dimTags_n, dim, ierr) &
    BIND(C, NAME="gmshModelOccGetEntities")
    IMPORT
    TYPE(C_PTR), INTENT(IN) :: dimTags
    INTEGER(C_SIZE_T), INTENT(OUT) :: dimTags_n
    INTEGER(C_INT), VALUE, INTENT(IN) :: dim
    INTEGER(C_INT), INTENT(OUT) :: ierr
  END SUBROUTINE gmshModelOccGetEntities
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

! Get the OpenCASCADE entities in the bounding box defined by the two points
! (`xmin', `ymin', `zmin') and (`xmax', `ymax', `zmax'). If `dim' is >= 0,
! return only the entities of the specified dimension (e.g. points if `dim'
! == 0).
!
! GMSH_API void gmshModelOccGetEntitiesInBoundingBox(
! const double xmin,
! const double ymin,
! const double zmin,
! const double xmax,
! const double ymax,
! const double zmax,
! int **tags, size_t *tags_n,
! const int dim,
! int *ierr);

INTERFACE
  SUBROUTINE gmshModelOccGetEntitiesInBoundingBox( &
    xmin, ymin, zmin, xmax, ymax, zmax, tags, tags_n, dim, ierr) &
    BIND(C, NAME="gmshModelOccGetEntitiesInBoundingBox")
    IMPORT
    REAL(C_DOUBLE), VALUE, INTENT(IN) :: xmin, ymin, zmin, xmax, ymax, zmax
    TYPE(C_PTR), INTENT(IN) :: tags
    INTEGER(C_SIZE_T), INTENT(OUT) :: tags_n
    INTEGER(C_INT), VALUE, INTENT(IN) :: dim
    INTEGER(C_INT), INTENT(OUT) :: ierr
  END SUBROUTINE gmshModelOccGetEntitiesInBoundingBox
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

! Get the bounding box (`xmin', `ymin', `zmin'), (`xmax', `ymax', `zmax') of
!  * the OpenCASCADE entity of dimension `dim' and tag `tag'.
!
! GMSH_API void gmshModelOccGetBoundingBox(
! const int dim,
! const int tag,
! double *xmin,
! double *ymin,
! double *zmin,
! double *xmax,
! double *ymax,
! double *zmax,
! int *ierr);

INTERFACE
  SUBROUTINE gmshModelOccGetBoundingBox( &
    dim, tag, xmin, ymin, zmin, xmax, ymax, zmax, ierr) &
    BIND(C, NAME="gmshModelOccGetBoundingBox")
    IMPORT
    INTEGER(C_INT), VALUE, INTENT(IN) :: dim, tag
    REAL(C_DOUBLE), INTENT(OUT) :: xmin, ymin, zmin, xmax, ymax, zmax
    INTEGER(C_INT), INTENT(OUT) :: ierr
  END SUBROUTINE gmshModelOccGetBoundingBox
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

! Get the mass of the OpenCASCADE entity of dimension `dim' and tag `tag'.
!
! GMSH_API void gmshModelOccGetMass(
! const int dim,
! const int tag,
! double *mass,
! int *ierr);

INTERFACE
  SUBROUTINE gmshModelOccGetMass(dim, tag, mass, ierr) &
    BIND(C, NAME="gmshModelOccGetMass")
    IMPORT
    INTEGER(C_INT), VALUE, INTENT(IN) :: dim, tag
    REAL(C_DOUBLE), INTENT(OUT) :: mass
    INTEGER(C_INT), INTENT(OUT) :: ierr
  END SUBROUTINE gmshModelOccGetMass
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

! Get the center of mass of the OpenCASCADE entity of dimension `dim' and tag
!  * `tag'.
!
! GMSH_API void gmshModelOccGetCenterOfMass(const int dim,
!                                           const int tag,
!                                           double *x,
!                                           double *y,
!                                           double *z,
!                                           int *ierr);

INTERFACE
  SUBROUTINE gmshModelOccGetCenterOfMass(dim, tag, x, y, z, ierr) &
    BIND(C, NAME="gmshModelOccGetCenterOfMass")
    IMPORT
    INTEGER(C_INT), VALUE, INTENT(IN) :: dim, tag
    REAL(C_DOUBLE), INTENT(OUT) :: x, y, z
    INTEGER(C_INT), INTENT(OUT) :: ierr
  END SUBROUTINE gmshModelOccGetCenterOfMass
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

! Get the matrix of inertia (by row) of the OpenCASCADE entity of dimension
!  * `dim' and tag `tag'.
!
! GMSH_API void gmshModelOccGetMatrixOfInertia(const int dim,
!                                              const int tag,
!                                              double **mat, size_t *mat_n,
!                                              int *ierr);

INTERFACE
  SUBROUTINE gmshModelOccGetMatrixOfInertia(dim, tag, mat, mat_n, ierr) &
    BIND(C, NAME="gmshModelOccGetMatrixOfInertia")
    IMPORT
    INTEGER(C_INT), VALUE, INTENT(IN) :: dim, tag
    TYPE(C_PTR), INTENT(IN) :: mat
    INTEGER(C_INT), INTENT(OUT) :: mat_n
    INTEGER(C_INT), INTENT(OUT) :: ierr
  END SUBROUTINE gmshModelOccGetMatrixOfInertia
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

! Get the maximum tag of entities of dimension `dim' in the OpenCASCADE CAD
!  * representation.
!
! GMSH_API int gmshModelOccGetMaxTag(const int dim,
!                                    int *ierr);

INTERFACE
  SUBROUTINE gmshModelOccGetMaxTag(dim, ierr) &
    BIND(C, NAME="gmshModelOccGetMaxTag")
    IMPORT
    INTEGER(C_INT), VALUE, INTENT(IN) :: dim
    INTEGER(C_INT), INTENT(OUT) :: ierr
  END SUBROUTINE gmshModelOccGetMaxTag
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

! Set the maximum tag `maxTag' for entities of dimension `dim' in the
! OpenCASCADE CAD representation.
!
! GMSH_API void gmshModelOccSetMaxTag(const int dim,
!                                     const int maxTag,
!                                     int *ierr);

INTERFACE
  SUBROUTINE gmshModelOccSetMaxTag(dim, maxTag, ierr) &
    BIND(C, NAME="gmshModelOccSetMaxTag")
    IMPORT
    INTEGER(C_INT), VALUE, INTENT(IN) :: dim
    INTEGER(C_INT), VALUE, INTENT(IN) :: maxTag
    INTEGER(C_INT), INTENT(OUT) :: ierr
  END SUBROUTINE gmshModelOccSetMaxTag
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

! Synchronize the OpenCASCADE CAD representation with the current Gmsh model.
! This can be called at any time, but since it involves a non trivial amount
! of processing, the number of synchronization points should normally be
! minimized. Without synchronization the entities in the OpenCASCADE CAD
! representation are not available to any function outside of the OpenCASCADE
! CAD kernel functions.
!
! GMSH_API void gmshModelOccSynchronize(int *ierr);

INTERFACE
  SUBROUTINE gmshModelOccSynchronize(ierr) &
    BIND(C, NAME="gmshModelOccSynchronize")
    IMPORT
    INTEGER(C_INT), INTENT(OUT) :: ierr
  END SUBROUTINE gmshModelOccSynchronize
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE GmshModelOccInterface
