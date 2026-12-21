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

!> author: Shion Shimizu
! date: 2026-10-24
! summary: Builds VTK unstructured grid data from a mesh, FEDOF and fields
!
! This module converts EASIFEM data into the arrays of a VTK
! unstructured grid. The VTK writers, such as `VtkHDF5File_`, use them.
! The arrays are:
!
! - `points(3, nPoints)`: coordinates of the points.
! - `connectivity(:)`: zero based point ids of the cells, in VTK node
!   order.
! - `offsets(nCells + 1)`: the point ids of cell `i` are
!   `connectivity(offsets(i) + 1 : offsets(i + 1))`.
! - `types(nCells)`: VTK cell types.
!
! The module supports two kinds of grids.
!
! - Linear grid. The points are the nodes of the mesh. The cells are
!   the elements of the mesh. Point data are the vertex DOFs of a field.
! - Lagrange grid. Each cell has its own Lagrange points, which are
!   equidistant and have the order of the FEDOF. Neighbouring cells do
!   not share points. The shape functions of the FEDOF give the field
!   at these points. Hence any FEDOF works, for example Lagrange or
!   hierarchical. Higher order VTK Lagrange cells show a higher order
!   solution.
!
! See also: [[VTKGetLinearGrid]], [[VTKGetLagrangeGrid]],
! [[VTKGetVertexValues]], [[VTKGetLagrangeValues]], [[VTKGetFieldCompo]]

MODULE VTKMeshUtility
USE AbstractMesh_Class, ONLY: AbstractMesh_
USE AbstractNodeField_Class, ONLY: AbstractNodeField_
USE FEDOF_Class, ONLY: FEDOF_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: INT8
IMPLICIT NONE
PRIVATE

PUBLIC :: VTKGetLinearGrid
PUBLIC :: VTKGetLagrangeGrid
PUBLIC :: VTKGetVertexValues
PUBLIC :: VTKGetLagrangeValues
PUBLIC :: VTKGetFieldCompo

!----------------------------------------------------------------------------
!                                                VTKGetLinearGrid@Methods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-10-24
! summary: VTK unstructured grid from the nodes and elements of a mesh
!
! This routine builds the VTK grid of a mesh.
! The points are all the nodes of the mesh, in local node order.
! The cells are the active elements of the mesh.
! The routine skips inactive elements.
! The mesh may hold elements of different types.
!
! The routine takes the VTK cell type and node order of each element
! from its element type. It reallocates all output arrays.
! The coordinates not stored in the mesh, such as `z` in 2D, are zero.
! The point ids are zero based.
!
! In debug builds the routine raises an error when an element has no VTK
! cell type.
!
! @note
! `nCells` is the number of active elements. It can be smaller than
! the number of elements in the mesh.
! @endnote
!
! Formula:
!   The point ids of cell `i` are
!   $$ \text{connectivity}(\text{offsets}(i)+1 : \text{offsets}(i+1)) $$
!
! Examples
!
! - [test 1](|classes|VTKMeshUtility/examples/VTKGetLinearGrid_test_1.F90)
! - [test 2](|classes|VTKMeshUtility/examples/VTKGetLinearGrid_test_2.F90)
!
! Changes:
!
! - 2026-12-20: The check of the VTK cell type runs only in debug
!     builds
!
! See also: [[VTKGetLagrangeGrid]], [[VTKGetVertexValues]]

INTERFACE
  MODULE SUBROUTINE VTKGetLinearGrid(mesh, points, connectivity, &
                                     offsets, types)
    CLASS(AbstractMesh_), INTENT(INOUT) :: mesh
    !! mesh, its nodes become the points
    REAL(DFP), ALLOCATABLE, INTENT(INOUT) :: points(:, :)
    !! coordinates of the points, `SIZE(points) = (3, nPoints)`
    INTEGER(I4B), ALLOCATABLE, INTENT(INOUT) :: connectivity(:)
    !! zero based point ids of the cells
    INTEGER(I4B), ALLOCATABLE, INTENT(INOUT) :: offsets(:)
    !! end of each cell in `connectivity`
    !! `SIZE(offsets) = nCells + 1`, `offsets(1) = 0`
    INTEGER(INT8), ALLOCATABLE, INTENT(INOUT) :: types(:)
    !! VTK cell types, `SIZE(types) = nCells`
  END SUBROUTINE VTKGetLinearGrid
END INTERFACE

!----------------------------------------------------------------------------
!                                               VTKGetLagrangeGrid@Methods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-10-24
! summary: VTK unstructured grid of Lagrange cells from a FEDOF
!
! This routine builds a VTK grid with one Lagrange cell for each active
! element of the mesh of `fedof`. The order of a cell is the cell order
! of `fedof`. The routine reallocates all output arrays.
!
! A VTK Lagrange cell has the same order in all directions. If the
! orders of a cell differ by direction, the routine uses the largest
! one, so the plot does not lose resolution.
!
! For each active element, the routine does the following.
!
! 1. It reads the cell order `p` from `fedof`.
! 2. It picks the VTK cell type and node order from the element
!    topology and `p`. For example, a triangle with `p = 2` gives
!    `VTK_QUADRATIC_TRIANGLE`.
! 3. It computes the equidistant Lagrange points of order `p` in the
!    reference element.
! 4. It maps these points to the physical element with the shape
!    functions of `geofedof`.
!
! Cells do not share points, so the grid is discontinuous.
! The point order is the same as in [[VTKGetLagrangeValues]]. Hence the
! values computed there match the points computed here.
!
! In debug builds the routine raises an error when no VTK cell type
! exists for a topology and order. For example, a triangle with `p >= 3`
! has no VTK cell type.
!
! Examples
!
! - [test 1](|classes|VTKMeshUtility/examples/VTKGetLagrangeGrid_test_1.F90)
! - [test 2](|classes|VTKMeshUtility/examples/VTKGetLagrangeGrid_test_2.F90)
!
! Changes:
!
! - 2026-12-20: The order of a cell is the largest of its orders, and
!     the check of the VTK cell type runs only in debug builds
!
! See also: [[VTKGetLagrangeValues]], [[VTKGetLinearGrid]]

INTERFACE
  MODULE SUBROUTINE VTKGetLagrangeGrid(fedof, geofedof, points, &
                                       connectivity, offsets, types)
    CLASS(FEDOF_), INTENT(INOUT) :: fedof
    !! FEDOF of the field, it sets the cell order
    CLASS(FEDOF_), INTENT(INOUT) :: geofedof
    !! FEDOF of the geometry, it maps points to the physical element
    REAL(DFP), ALLOCATABLE, INTENT(INOUT) :: points(:, :)
    !! coordinates of the points, `SIZE(points) = (3, nPoints)`
    INTEGER(I4B), ALLOCATABLE, INTENT(INOUT) :: connectivity(:)
    !! zero based point ids of the cells
    INTEGER(I4B), ALLOCATABLE, INTENT(INOUT) :: offsets(:)
    !! end of each cell in `connectivity`
    !! `SIZE(offsets) = nCells + 1`, `offsets(1) = 0`
    INTEGER(INT8), ALLOCATABLE, INTENT(INOUT) :: types(:)
    !! VTK cell types, `SIZE(types) = nCells`
  END SUBROUTINE VTKGetLagrangeGrid
END INTERFACE

!----------------------------------------------------------------------------
!                                               VTKGetVertexValues@Methods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-10-24
! summary: Values of a nodal field at the points of the linear grid
!
! This routine returns the vertex values of a field. They match the
! points of [[VTKGetLinearGrid]]. The routine takes the first `nPoints`
! DOFs of the field, which are the vertex DOFs in local node order.
!
! - For a `ScalarField_`, `values` has one row.
! - For a `VectorField_`, `values` has three rows. Missing components
!   are zero.
!
! In debug builds the routine raises an error for other field types,
! and when the field has fewer than `nPoints` DOFs.
!
! @note
! Use the number of points of the grid as `nPoints`. The field must
! live on the mesh of that grid.
! @endnote
!
! Examples
!
! - [test 1](|classes|VTKMeshUtility/examples/VTKGetVertexValues_test_1.F90)
!
! Changes:
!
! - 2026-12-20: The checks run only in debug builds
!
! See also: [[VTKGetLinearGrid]], [[VTKGetFieldCompo]]

INTERFACE
  MODULE SUBROUTINE VTKGetVertexValues(field, nPoints, values)
    CLASS(AbstractNodeField_), INTENT(INOUT) :: field
    !! nodal field, `ScalarField_` or `VectorField_`
    INTEGER(I4B), INTENT(IN) :: nPoints
    !! number of points of the linear grid
    REAL(DFP), ALLOCATABLE, INTENT(INOUT) :: values(:, :)
    !! values at the points, `SIZE(values) = (ncomp, nPoints)`
    !! `ncomp` is 1 for a scalar field and 3 for a vector field
  END SUBROUTINE VTKGetVertexValues
END INTERFACE

!----------------------------------------------------------------------------
!                                             VTKGetLagrangeValues@Methods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-10-24
! summary: Values of a nodal field at the points of the Lagrange grid
!
! This routine evaluates a field at the Lagrange points of each active
! cell. These are the points of [[VTKGetLagrangeGrid]], in the same
! order. The routine uses the shape functions of the FEDOF of `field`.
!
! - For a `ScalarField_`, `values` has one row.
! - For a `VectorField_`, `values` has three rows. Missing components
!   are zero.
!
! In debug builds the routine raises an error when `field` has no FEDOF
! or no geometry FEDOF, and for other field types.
!
! @note
! Build the grid with the `fedof` and `geofedof` of the same field.
! Then the columns of `values` match the columns of `points`.
! @endnote
!
! Formula:
!   The value at a Lagrange point $\xi_k$ is
!   $$ u(\xi_k) = \sum_{I} N^I(\xi_k) u_I $$
!
! Examples
!
! - [test 1](|classes|VTKMeshUtility/examples/VTKGetLagrangeValues_test_1.F90)
!
! Changes:
!
! - 2026-12-20: The checks run only in debug builds
!
! See also: [[VTKGetLagrangeGrid]], [[VTKGetFieldCompo]]

INTERFACE
  MODULE SUBROUTINE VTKGetLagrangeValues(field, values)
    CLASS(AbstractNodeField_), INTENT(INOUT) :: field
    !! nodal field, `ScalarField_` or `VectorField_`
    REAL(DFP), ALLOCATABLE, INTENT(INOUT) :: values(:, :)
    !! values at the points, `SIZE(values) = (ncomp, nPoints)`
    !! `ncomp` is 1 for a scalar field and 3 for a vector field
  END SUBROUTINE VTKGetLagrangeValues
END INTERFACE

!----------------------------------------------------------------------------
!                                                 VTKGetFieldCompo@Methods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-10-24
! summary: Number of VTK components of a nodal field
!
! This function returns the number of components that a VTK writer
! uses for a field. It returns 1 for a `ScalarField_` and 3 for a
! `VectorField_`. It returns 0 for any other field type.
!
! Returns:
!   ans : INTEGER(I4B) - number of components, 0, 1 or 3
!
! Examples
!
! - [test 1](|classes|VTKMeshUtility/examples/VTKGetFieldCompo_test_1.F90)
!
! See also: [[VTKGetVertexValues]], [[VTKGetLagrangeValues]]

INTERFACE
  MODULE FUNCTION VTKGetFieldCompo(field) RESULT(ans)
    CLASS(AbstractNodeField_), INTENT(IN) :: field
    !! nodal field
    INTEGER(I4B) :: ans
    !! number of components
  END FUNCTION VTKGetFieldCompo
END INTERFACE

END MODULE VTKMeshUtility
