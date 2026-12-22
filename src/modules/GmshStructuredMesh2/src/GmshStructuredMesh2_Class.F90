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

MODULE GmshStructuredMesh2_Class
USE BaseType, ONLY: IntVector_
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: RealMatrix_
USE BaseType, ONLY: RealVector_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B, DFP, LGT
USE Gmsh_Class, ONLY: Gmsh_
USE String_Class, ONLY: String
USE Tomlf, ONLY: toml_table
USE TxtFile_Class, ONLY: TxtFile_
IMPLICIT NONE

PRIVATE
PUBLIC :: GmshStructuredMesh2_
PUBLIC :: GmshStructuredMesh2Pointer_
PUBLIC :: TypeGmshStructuredMesh2Opt

!----------------------------------------------------------------------------
!                                                    GmshStructuredMesh2Opt_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-22
! summary: Constants for the mesh types of GmshStructuredMesh2
!
! Holds the codes and the Gmsh names of the mesh types of a
! transfinite segment.
! Use the parameter `TypeGmshStructuredMesh2Opt` to read them.
! For example, `TypeGmshStructuredMesh2Opt%bump`.

TYPE :: GmshStructuredMesh2Opt_
  INTEGER(I4B) :: progression = math%one_i
  !! code of the `Progression` mesh type, equal to 1
  INTEGER(I4B) :: bump = math%two_i
  !! code of the `Bump` mesh type, equal to 2
  CHARACTER(11) :: progression_char = "Progression"
  !! Gmsh name of the `Progression` mesh type
  CHARACTER(4) :: bump_char = "Bump"
  !! Gmsh name of the `Bump` mesh type
END TYPE GmshStructuredMesh2Opt_

!----------------------------------------------------------------------------
!                                                 TypeGmshStructuredMesh2Opt
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Constant of type `GmshStructuredMesh2Opt_`
!
! Use it to pass the mesh type codes to `Initiate`.
! For example, `TypeGmshStructuredMesh2Opt%progression`.

TYPE(GmshStructuredMesh2Opt_), PARAMETER :: TypeGmshStructuredMesh2Opt = &
                                            GmshStructuredMesh2Opt_()

!----------------------------------------------------------------------------
!                                                      GmshStructuredMesh2_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-03
! summary:  The data type to create structured mesh by using Gmsh
!
! `GmshStructuredMesh2_` describes a structured 2D mesh of
! quadrilateral cells.
! The mesh is the tensor product of the points on axis 1 and axis 2.
! The points of an axis divide it into segments.
! Each segment has its own number of transfinite points.
!
! The typical use has three steps.
!
! 1. Call `Initiate` or `ImportFromToml` to set up the grid.
! 2. Call `Generate` to build the mesh with Gmsh.
! 3. Call `DEALLOCATE` to free the data.
!
! `Initiate` sets the components. Do not change them by hand.

TYPE :: GmshStructuredMesh2_
  ! PRIVATE
  LOGICAL(LGT) :: recombineAll = math%yes
  !! If true, `Generate` recombines the surfaces into quadrangles.
  !! The default is true.
  TYPE(String) :: filename
  !! Name of the mesh file that `Generate` writes
  TYPE(RealMatrix_) :: points(2)
  !! Points on the two axes.
  !! `points(1)` holds the points on axis 1.
  !! `points(2)` holds the points on axis 2.
  INTEGER(I4B) :: tPoints(2) = 0
  !! Number of points on axis 1 and on axis 2
  REAL(DFP), ALLOCATABLE :: allPoints(:, :)
  !! Coordinates of all the points of the grid
  TYPE(IntVector_) :: transfinitePoints(2)
  !! Number of transfinite points on each segment of an axis.
  !! `transfinitePoints(1)` is for axis 1.
  !! `transfinitePoints(2)` is for axis 2.
  TYPE(RealVector_) :: transfiniteCoeff(2)
  !! Transfinite coefficient on each segment of an axis
  TYPE(IntVector_) :: transfiniteMeshType(2)
  !! Mesh type code on each segment of an axis
  INTEGER(I4B), ALLOCATABLE :: edge_tfp(:)
  !! Number of transfinite points on each edge
  REAL(DFP), ALLOCATABLE :: edge_coeff(:)
  !! Transfinite coefficient on each edge
  TYPE(String), ALLOCATABLE :: edge_meshType(:)
  !! Mesh type name of each edge
  INTEGER(I4B), ALLOCATABLE :: edges(:, :)
  !! Point numbers at the two ends of each edge
  INTEGER(I4B) :: tEdges1 = 0
  !! Number of edges parallel to axis 1
  INTEGER(I4B) :: tEdges2 = 0
  !! Number of edges parallel to axis 2
  INTEGER(I4B) :: tEdges = 0
  !! Total number of edges, `tEdges1 + tEdges2`
  INTEGER(I4B), ALLOCATABLE :: curveLoops(:, :)
  !! Signed edge numbers around each cell, one column per cell.
  !! A negative number means the edge runs against the loop direction.
  INTEGER(I4B) :: tSurfaces = 0
  !! Total number of surfaces, one for each cell
  INTEGER(I4B), ALLOCATABLE :: pointTags(:)
  !! Gmsh tags of the points, in node order. `GeneratePoints` sets it.
  INTEGER(I4B), ALLOCATABLE :: curveTags(:)
  !! Gmsh tags of the edges, in edge order. `GenerateCurves` sets it.

CONTAINS
  PRIVATE

  !@ConstructorMethods
  PROCEDURE, PUBLIC, PASS(obj) :: Initiate => obj_Initiate
  PROCEDURE, PUBLIC, PASS(obj) :: DEALLOCATE => obj_Deallocate

  !@GenerateMethods
  PROCEDURE, PUBLIC, PASS(obj) :: Generate => obj_Generate
  PROCEDURE, PUBLIC, PASS(obj) :: GeneratePoints => obj_GeneratePoints
  PROCEDURE, PUBLIC, PASS(obj) :: GenerateCurves => obj_GenerateCurves
  PROCEDURE, PUBLIC, PASS(obj) :: GenerateSurfaces => obj_GenerateSurfaces

  !@IOMethods
  PROCEDURE, PUBLIC, PASS(obj) :: Display => obj_Display

  !@GetMethods
  PROCEDURE, PUBLIC, PASS(obj) :: GetNodeNumber => obj_GetNodeNumber
  !! Returns the node number at position `(i, j)`
  PROCEDURE, PUBLIC, PASS(obj) :: GetEdgeNumberOnAxis1 => &
    obj_GetEdgeNumberOnAxis1
  !! Returns the number of an edge parallel to axis 1
  PROCEDURE, PUBLIC, PASS(obj) :: GetEdgeNumberOnAxis2 => &
    obj_GetEdgeNumberOnAxis2
  !! Returns the number of an edge parallel to axis 2
  PROCEDURE, PUBLIC, PASS(obj) :: GetMeshTypeName => &
    obj_GetMeshTypeName
  !! Returns the mesh type name for a mesh type code

  !@TomlMethods
  PROCEDURE, PUBLIC, PASS(obj) :: ImportFromToml1 => obj_ImportFromToml1
  !! Initiates the object from a TOML table
  PROCEDURE, PUBLIC, PASS(obj) :: ImportFromToml2 => obj_ImportFromToml2
  !! Initiates the object from a TOML file
  GENERIC, PUBLIC :: ImportFromToml => ImportFromToml1, ImportFromToml2
  !! Generic name for `ImportFromToml1` and `ImportFromToml2`
END TYPE GmshStructuredMesh2_

!----------------------------------------------------------------------------
!                                                 GmshStructuredMesh2Pointer_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Pointer to `GmshStructuredMesh2_`
!
! Use it to build arrays of pointers to structured meshes.

TYPE :: GmshStructuredMesh2Pointer_
  CLASS(GmshStructuredMesh2_), POINTER :: ptr => NULL()
END TYPE GmshStructuredMesh2Pointer_

!----------------------------------------------------------------------------
!                                                Initiate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-04
! summary:  Initiate the object from the points on two axes
!
! Sets up a structured 2D grid of quadrilateral cells.
! The grid is the tensor product of two sets of points.
! The point at position `(i, j)` has the coordinates
! `pointsOnAxis1(:, i) + pointsOnAxis2(:, j)`, for all three
! coordinates. So the grid can lie on any plane, for example z = 1.
!
! The routine does the following.
!
! 1. It clears the old content of `obj` by calling `DEALLOCATE`.
! 2. It stores the points and the transfinite data of both axes.
! 3. It builds the list of all points, the edges and the curve loops.
!
! Segment `k` of an axis lies between point `k` and point `k+1`.
! Every edge on this segment gets the settings of segment `k`.
!
! @note
! Each optional array must have one entry per segment of its axis.
! That is one less than the number of points on the axis.
! Debug builds check the size. Release builds do not.
! @endnote
!
! Changes:
!   - 2026-12-22: the z-coordinates of the points are used. Before,
!     the routine read only x and y, and z was 0 (#1022).
!
! Examples
!
! - [test 1](|classes|GmshStructuredMesh2/examples/Initiate_test_1.F90)
!   default options
! - [test 2](|classes|GmshStructuredMesh2/examples/Initiate_test_2.F90)
!   with mesh types, coefficients and `recombineAll`
! - [test 3](|classes|GmshStructuredMesh2/examples/Initiate_test_3.F90)
!   a grid on a tilted plane
!
! See also: [[obj_Generate]], [[obj_Deallocate]], [[obj_GetNodeNumber]]

INTERFACE
  MODULE SUBROUTINE obj_Initiate( &
    obj, filename, pointsOnAxis1, transfinitePointsOnAxis1, &
    pointsOnAxis2, transfinitePointsOnAxis2, recombineAll, &
    meshTypeOnAxis1, meshTypeOnAxis2, coeffOnAxis1, coeffOnAxis2)
    CLASS(GmshStructuredMesh2_), INTENT(INOUT) :: obj
    !! Gmsh structured mesh
    CHARACTER(*), INTENT(IN) :: filename
    !! name of the mesh file that `Generate` writes
    REAL(DFP), INTENT(IN) :: pointsOnAxis1(:, :)
    !! points on axis 1, size is (3, n1) for n1 points
    INTEGER(I4B), INTENT(IN) :: transfinitePointsOnAxis1(:)
    !! number of transfinite points on each segment of axis 1,
    !! `transfinitePointsOnAxis1(ii)` is for segment `ii`,
    !! size is n1 - 1
    REAL(DFP), INTENT(IN) :: pointsOnAxis2(:, :)
    !! points on axis 2, size is (3, n2) for n2 points
    INTEGER(I4B), INTENT(IN) :: transfinitePointsOnAxis2(:)
    !! number of transfinite points on each segment of axis 2,
    !! `transfinitePointsOnAxis2(ii)` is for segment `ii`,
    !! size is n2 - 1
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: recombineAll
    !! if true, `Generate` recombines the surfaces into quadrangles.
    !! The default is true.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: meshTypeOnAxis1(:)
    !! mesh type on each segment of axis 1, size is n1 - 1,
    !! use `TypeGmshStructuredMesh2Opt%progression` (default)
    !! or `TypeGmshStructuredMesh2Opt%bump`
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: meshTypeOnAxis2(:)
    !! mesh type on each segment of axis 2, size is n2 - 1,
    !! same codes as `meshTypeOnAxis1`
    REAL(DFP), OPTIONAL, INTENT(IN) :: coeffOnAxis1(:)
    !! transfinite coefficient on each segment of axis 1,
    !! size is n1 - 1, default is 1
    REAL(DFP), OPTIONAL, INTENT(IN) :: coeffOnAxis2(:)
    !! transfinite coefficient on each segment of axis 2,
    !! size is n2 - 1, default is 1
  END SUBROUTINE obj_Initiate
END INTERFACE

!----------------------------------------------------------------------------
!                                              Deallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-04
! summary:  Deallocate data
!
! Frees all arrays of `obj` and resets its counters to zero.
! It also sets `recombineAll` to true and clears `filename`.
!
! Examples
!
! - [test 1](|classes|GmshStructuredMesh2/examples/Deallocate_test_1.F90)
!
! See also: [[obj_Initiate]]

INTERFACE
  MODULE SUBROUTINE obj_Deallocate(obj)
    CLASS(GmshStructuredMesh2_), INTENT(INOUT) :: obj
    !! Gmsh structured mesh
  END SUBROUTINE obj_Deallocate
END INTERFACE

!----------------------------------------------------------------------------
!                                                   Generate@GenerateMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-03
! summary:  Generate the mesh and write it to the mesh file
!
! Builds the geometry in `gmsh`, meshes it in 2D and writes
! the mesh to `obj%filename`.
!
! 1. It adds the points, the curves and the surfaces to `gmsh`.
! 2. It synchronizes the geometry with the Gmsh model.
! 3. It sets the option `Mesh.SaveAll` to 1.
! 4. It generates the 2D mesh.
! 5. It writes the mesh file.
!
! The model can already hold other entities: the routine uses the
! tags that Gmsh gives to the new points, curves and surfaces.
!
! @note
! Call [[obj_Initiate]] first. The caller must set up the Gmsh
! session `gmsh` before the call.
! @endnote
!
! Changes:
!   - 2026-12-22: the grid is right in a model that already has
!     entities. Before, the routine assumed that the tags of the new
!     points, curves and surfaces started at 1 (#1023).
!
! Examples
!
! - [test 1](|classes|GmshStructuredMesh2/examples/Generate_test_1.F90)
! - [test 2](|classes|GmshStructuredMesh2/examples/Generate_test_2.F90)
!   a model that already has a triangle
!
! See also: [[obj_GeneratePoints]], [[obj_GenerateCurves]],
! [[obj_GenerateSurfaces]]

INTERFACE
  MODULE SUBROUTINE obj_Generate(obj, gmsh)
    CLASS(GmshStructuredMesh2_), INTENT(inout) :: obj
    !! Gmsh structured mesh
    CLASS(Gmsh_), INTENT(INOUT) :: gmsh
    !! Gmsh session that receives the geometry and the mesh
  END SUBROUTINE obj_Generate
END INTERFACE

!----------------------------------------------------------------------------
!                                             GeneratePoints@GenerateMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-04
! summary:  Add the points of the grid to Gmsh
!
! Adds every point of `obj` to the Gmsh geometry, with mesh size 1.
! The points go in the order of their node numbers.
! The tags that Gmsh gives them go to `obj%pointTags`.
!
! Changes:
!   - 2026-12-22: stores the tags of the points in `obj%pointTags`
!     (#1023).
!
! Examples
!
! - [test 1](|classes|GmshStructuredMesh2/examples/GeneratePoints_test_1.F90)
!
! See also: [[obj_Generate]], [[obj_GetNodeNumber]]

INTERFACE
  MODULE SUBROUTINE obj_GeneratePoints(obj, gmsh)
    CLASS(GmshStructuredMesh2_), INTENT(INOUT) :: obj
    !! Gmsh structured mesh
    CLASS(Gmsh_), INTENT(INOUT) :: gmsh
    !! Gmsh session that receives the points
  END SUBROUTINE obj_GeneratePoints
END INTERFACE

!----------------------------------------------------------------------------
!                                             GenerateCurves@GenerateMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-04
! summary:  Add the edges of the grid to Gmsh as transfinite lines
!
! Adds every edge of `obj` as a straight line between two points.
! It then marks each line as a transfinite curve.
! The number of points, the mesh type and the coefficient come from
! the axis segment that holds the edge.
! The tags that Gmsh gives the lines go to `obj%curveTags`.
!
! @note
! Call [[obj_GeneratePoints]] first. The lines join the points by
! their tags in `obj%pointTags`. In a debug build, a call without
! these tags is an error.
! @endnote
!
! Changes:
!   - 2026-12-22: uses the point tags in `obj%pointTags` and stores the
!     tags of the lines in `obj%curveTags`. Before, it used the node
!     numbers as point tags and the edge numbers as curve tags (#1023).
!
! Examples
!
! - [test 1](|classes|GmshStructuredMesh2/examples/GenerateCurves_test_1.F90)
!
! See also: [[obj_Generate]]

INTERFACE
  MODULE SUBROUTINE obj_GenerateCurves(obj, gmsh)
    CLASS(GmshStructuredMesh2_), INTENT(INOUT) :: obj
    !! Gmsh structured mesh
    CLASS(Gmsh_), INTENT(INOUT) :: gmsh
    !! Gmsh session that receives the curves
  END SUBROUTINE obj_GenerateCurves
END INTERFACE

!----------------------------------------------------------------------------
!                                           GenerateSurfaces@GenerateMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-04
! summary:  Add the surfaces of the grid to Gmsh
!
! Adds one plane surface for each cell of the grid.
! Each surface is a transfinite surface.
! If `obj%recombineAll` is true, each surface is also recombined
! into quadrangles.
!
! @note
! Call [[obj_GenerateCurves]] first. The curve loops use the curve
! tags in `obj%curveTags`. In a debug build, a call without these
! tags is an error.
! @endnote
!
! Changes:
!   - 2026-12-22: uses the curve tags in `obj%curveTags` and the tags
!     that Gmsh gives the curve loops and surfaces. Before, it used
!     the edge numbers as curve tags and the cell numbers as loop and
!     surface tags (#1023).
!
! Examples
!
! - [test 1](|classes|GmshStructuredMesh2/examples/GenerateSurfaces_test_1.F90)
!
! See also: [[obj_Generate]]

INTERFACE
  MODULE SUBROUTINE obj_GenerateSurfaces(obj, gmsh)
    CLASS(GmshStructuredMesh2_), INTENT(INOUT) :: obj
    !! Gmsh structured mesh
    CLASS(Gmsh_), INTENT(INOUT) :: gmsh
    !! Gmsh session that receives the surfaces
  END SUBROUTINE obj_GenerateSurfaces
END INTERFACE

!----------------------------------------------------------------------------
!                                                          Display@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-04
! summary:  Display the content
!
! Prints `msg`, then the data of `obj`.
! This covers the points, the transfinite data, the mesh type name of
! each edge, the edges, the curve loops and the counters.
! For each allocatable array it prints whether the array is
! allocated, and the array only if it is. So `Display` also works
! before `Initiate` and after `DEALLOCATE`.
!
! Changes:
!   - 2026-12-22: works on an object without allocated arrays, shows
!     the mesh type name of each edge, and `obj` is `INTENT(IN)`.
!     Before, an empty object could crash (#1024).
!
! Examples
!
! - [test 1](|classes|GmshStructuredMesh2/examples/Display_test_1.F90)
! - [test 2](|classes|GmshStructuredMesh2/examples/Display_test_2.F90)
!   an empty, an initiated and a deallocated object

INTERFACE
  MODULE SUBROUTINE obj_Display(obj, msg, unitNo)
    CLASS(GmshStructuredMesh2_), INTENT(IN) :: obj
    !! Gmsh structured mesh
    CHARACTER(*), INTENT(IN) :: msg
    !! message printed before the content
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitNo
    !! unit number of the output, default is the screen
  END SUBROUTINE obj_Display
END INTERFACE

!----------------------------------------------------------------------------
!                                                 GetMeshTypeName@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2026-03-19
! summary: Get the mesh type name from integer code
!
! Returns the Gmsh name of a transfinite mesh type.
! The code `TypeGmshStructuredMesh2Opt%progression` gives
! `"Progression"`. The code `TypeGmshStructuredMesh2Opt%bump` gives
! `"Bump"`.
! Any other code gives `"Bump"`; in a debug build it is also an error.
!
! Changes:
!   - 2026-12-22: an unknown code is an error in a debug build. Before,
!     it gave `"Bump"` without a message (#1021).
!
! Examples
!
! - [test 1](|classes|GmshStructuredMesh2/examples/GetMeshTypeName_test_1.F90)
! - [test 2](|classes|GmshStructuredMesh2/examples/GetMeshTypeName_test_2.F90)
!   gives an unknown code

INTERFACE
  MODULE FUNCTION obj_GetMeshTypeName(obj, meshType) RESULT(ans)
    CLASS(GmshStructuredMesh2_), INTENT(IN) :: obj
    !! Gmsh structured mesh
    INTEGER(I4B), INTENT(IN) :: meshType
    !! mesh type code
    CHARACTER(:), ALLOCATABLE :: ans
    !! name of the mesh type
  END FUNCTION obj_GetMeshTypeName
END INTERFACE

!----------------------------------------------------------------------------
!                                                   GetNodeNumber@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Get the node number of the point at position (i, j)
!
! Returns the number of the point that is the `i`-th on axis 1 and the
! `j`-th on axis 2.
! The numbering runs along axis 1 first.
! The result is `ans = (j - 1) * n1 + i`, where `n1` is the number of
! points on axis 1.
!
! @note
! The function does not check that `i` and `j` are in range.
! @endnote
!
! Examples
!
! - [test 1](|classes|GmshStructuredMesh2/examples/GetNodeNumber_test_1.F90)
!
! See also: [[obj_GetEdgeNumberOnAxis1]]

INTERFACE
  MODULE FUNCTION obj_GetNodeNumber(obj, i, j) RESULT(ans)
    CLASS(GmshStructuredMesh2_), INTENT(IN) :: obj
    !! Gmsh structured mesh
    INTEGER(I4B), INTENT(IN) :: i
    !! position on axis 1, from 1 to n1
    INTEGER(I4B), INTENT(IN) :: j
    !! position on axis 2, from 1 to n2
    INTEGER(I4B) :: ans
    !! node number
  END FUNCTION obj_GetNodeNumber
END INTERFACE

!----------------------------------------------------------------------------
!                                            GetEdgeNumberOnAxis1@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Get the number of an edge parallel to axis 1
!
! Returns the number of the edge that starts at the point `(i, j)`
! and runs along axis 1 to the point `(i + 1, j)`.
! The edges parallel to axis 1 come first, numbered along axis 1.
! The result is `ans = (j - 1) * (n1 - 1) + i`.
!
! @note
! The function does not check that `i` and `j` are in range.
! @endnote
!
! Examples
!
! - [test 1](|classes|GmshStructuredMesh2/examples/GetEdgeNumberOnAxis1_test_1.F90)
!
! See also: [[obj_GetEdgeNumberOnAxis2]], [[obj_GetNodeNumber]]

INTERFACE
  MODULE FUNCTION obj_GetEdgeNumberOnAxis1(obj, i, j) RESULT(ans)
    CLASS(GmshStructuredMesh2_), INTENT(IN) :: obj
    !! Gmsh structured mesh
    INTEGER(I4B), INTENT(IN) :: i
    !! position of the start point on axis 1, from 1 to n1 - 1
    INTEGER(I4B), INTENT(IN) :: j
    !! position of the start point on axis 2, from 1 to n2
    INTEGER(I4B) :: ans
    !! edge number
  END FUNCTION obj_GetEdgeNumberOnAxis1
END INTERFACE

!----------------------------------------------------------------------------
!                                             GetEdgeNumberOnAxis2@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Get the number of an edge parallel to axis 2
!
! Returns the number of the edge that starts at the point `(i, j)`
! and runs along axis 2 to the point `(i, j + 1)`.
! The edges parallel to axis 2 follow those parallel to axis 1.
! The result is `ans = tEdges1 + (j - 1) * n1 + i`, where `n1` is the
! number of points on axis 1.
!
! @note
! The function does not check that `i` and `j` are in range.
! @endnote
!
! Examples
!
! - [test 1](|classes|GmshStructuredMesh2/examples/GetEdgeNumberOnAxis2_test_1.F90)
!
! See also: [[obj_GetEdgeNumberOnAxis1]], [[obj_GetNodeNumber]]

INTERFACE
  MODULE FUNCTION obj_GetEdgeNumberOnAxis2(obj, i, j) RESULT(ans)
    CLASS(GmshStructuredMesh2_), INTENT(IN) :: obj
    !! Gmsh structured mesh
    INTEGER(I4B), INTENT(IN) :: i, j
    !! `i` is the position of the start point on axis 1, from 1 to n1.
    !! `j` is its position on axis 2, from 1 to n2 - 1.
    INTEGER(I4B) :: ans
    !! edge number
  END FUNCTION obj_GetEdgeNumberOnAxis2
END INTERFACE

!----------------------------------------------------------------------------
!                                                 ImportFromToml@TomlMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-20
! summary: Initiate the object from a TOML table
!
! Reads the grid from `table` and calls `Initiate`.
! The table has these keys.
!
! - `filename`: name of the mesh file.
!   The default is `"GmshStructuredMesh2.msh"`.
! - `recombineAll`: true or false. The default is true.
! - `pointsOnAxis1`: list of points, each point is `[x, y, z]`.
! - `pointsOnAxis2`: list of points, each point is `[x, y, z]`.
! - `transfinitePointsOnAxis1`: integers, one for each segment of
!   axis 1.
! - `transfinitePointsOnAxis2`: integers, one for each segment of
!   axis 2.
! - `meshTypeOnAxis1`: strings, one for each segment of axis 1.
! - `meshTypeOnAxis2`: strings, one for each segment of axis 2.
! - `coeffOnAxis1`: reals, one for each segment of axis 1.
!   The default is 1 on every segment.
! - `coeffOnAxis2`: reals, one for each segment of axis 2.
!   The default is 1 on every segment.
!
! The table must have the keys `pointsOnAxis1`, `pointsOnAxis2`,
! `transfinitePointsOnAxis1` and `transfinitePointsOnAxis2`.
!
! A mesh type string is `Progression` or `Bump`, in any case.
! Any other string means `Bump`; in a debug build it is also an error.
! If `meshTypeOnAxis1` or `meshTypeOnAxis2` has one entry, the
! routine applies that entry to every segment of the axis.
! The same holds for `coeffOnAxis1` and `coeffOnAxis2`.
! If a mesh type key is absent, `Initiate` uses its default.
!
! Changes:
!   - 2026-12-22: a missing `filename` gives the default. Before, a
!     debug build stopped with "filename not found." (#1020).
!   - 2026-12-22: the full mesh type name counts, and an unknown name
!     is an error in a debug build. Before, a name that started with
!     `P` meant `Progression` and any other name meant `Bump` (#1021).
!
! Examples
!
! - [test 1](|classes|GmshStructuredMesh2/examples/ImportFromToml_test_1.F90)
!   reads the table `mesh` of `GmshStructuredMesh2.toml`
! - [test 3](|classes|GmshStructuredMesh2/examples/ImportFromToml_test_3.F90)
!   reads a table without `filename`
! - [test 4](|classes|GmshStructuredMesh2/examples/ImportFromToml_test_4.F90)
!   reads known and unknown mesh type names
!
! See also: [[obj_ImportFromToml2]], [[obj_Initiate]]

INTERFACE
  MODULE SUBROUTINE obj_ImportFromToml1(obj, table)
    CLASS(GmshStructuredMesh2_), INTENT(INOUT) :: obj
    !! Gmsh structured mesh
    TYPE(toml_table), INTENT(INOUT) :: table
    !! TOML table that holds the keys above
  END SUBROUTINE obj_ImportFromToml1
END INTERFACE

!----------------------------------------------------------------------------
!                                                  ImportFromToml@TomlMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-06-13
! summary: Initiate the object from a TOML file
!
! Reads a TOML file and finds the table named `tomlName`.
! Then it initiates the object from that table.
! See [[obj_ImportFromToml1]] for the keys of the table.
!
! Pass the file as `afile` or as `filename`.
! In debug builds, the routine stops with an error if the table
! `tomlName` does not exist.
! If `printToml` is true, the routine prints the table to the screen
! before it imports the object.
!
! Changes:
!   - 2026-12-22: `printToml` prints the table. Before, the routine
!     ignored it (#1025).
!
! Examples
!
! - [test 2](|classes|GmshStructuredMesh2/examples/ImportFromToml_test_2.F90)
!   reads the table `minimal` of `GmshStructuredMesh2.toml`
! - [test 5](|classes|GmshStructuredMesh2/examples/ImportFromToml_test_5.F90)
!   prints the table `minimal` with `printToml`
!
! See also: [[obj_ImportFromToml1]], [[obj_Initiate]]

INTERFACE
  MODULE SUBROUTINE obj_ImportFromToml2(obj, tomlName, afile, filename, &
                                        printToml)
    CLASS(GmshStructuredMesh2_), INTENT(INOUT) :: obj
    !! Gmsh structured mesh
    CHARACTER(*), INTENT(IN) :: tomlName
    !! name of the TOML table to read
    TYPE(TxtFile_), OPTIONAL, INTENT(INOUT) :: afile
    !! text file that holds the TOML data
    CHARACTER(*), OPTIONAL, INTENT(IN) :: filename
    !! name of the TOML file.
    !! The routine opens, reads and closes it.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: printToml
    !! if true, print the table to the screen. The default is false.
  END SUBROUTINE obj_ImportFromToml2
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE GmshStructuredMesh2_Class
