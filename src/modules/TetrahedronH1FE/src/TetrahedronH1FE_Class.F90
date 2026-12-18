! This program is a part of EASIFEM library
! Expandable And Scalable Infrastructure for Finite Element Methods
! htttps://www.easifem.com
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

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-29
! summary: TetrahedronH1FE public interfaces
!
! Defines the finite element type, its pointer wrapper and the procedures
! declared in this module. Implementations reside in the corresponding
! submodule.
!
MODULE TetrahedronH1FE_Class
USE AbstractFE_Class, ONLY: AbstractFE_
USE BaseType, ONLY: QuadraturePoint_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: LGT
IMPLICIT NONE
PRIVATE

PUBLIC :: TetrahedronH1FE_
PUBLIC :: TetrahedronH1FEPointer_

!----------------------------------------------------------------------------
!                                                           TetrahedronH1FE_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-29
! summary: Abstract H1 finite element on a tetrahedron
!
! This type is the base of the tetrahedron H1 elements. It adds no data
! components to [[AbstractFE_]]. It implements the quadrature and
! interpolation point bindings for a tetrahedron.
!
! The type is abstract. Use `TetrahedronH1LagrangeFE_` or
! `TetrahedronH1HierarchicalFE_` instead.
!
! Changes:
!
! - 2026-12-17: the quadrature and interpolation point bindings work;
!   they were placeholders.
! - 2026-12-17: add `FixOrientOfNptrs` and `SetOrientation`.
!
! Examples
!
! - [test 1](|classes|TetrahedronH1FE/examples/TetrahedronH1LagrangeFE_BaseGetQuadraturePoints_test_1.F90)
!
! See also: [[AbstractFE_]]
TYPE, ABSTRACT, EXTENDS(AbstractFE_) :: TetrahedronH1FE_
CONTAINS
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: GetQuadraturePoints => &
    obj_GetQuadraturePoints
  !! Get Quadrature Points.
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: &
    GetFacetQuadraturePoints => obj_GetFacetQuadraturePoints
  !! Get Facet Quadrature Points.
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: SetQuadratureOrder => &
    obj_SetQuadratureOrder
  !! Set Quadrature Order.
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: SetQuadratureType => &
    obj_SetQuadratureType
  !! Set Quadrature Type.
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: GetInterpolationPoints => &
    obj_GetInterpolationPoints
  !! Get Interpolation Points.
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: &
    GetTotalInterpolationPoints => obj_GetTotalInterpolationPoints
  !! Get Total Interpolation Points.
  PROCEDURE, PUBLIC, PASS(obj) :: FixOrientOfNptrs => obj_FixOrientOfNptrs
  !! Reorders the node numbers according to the edge orientations.
  PROCEDURE, PUBLIC, PASS(obj) :: SetOrientation => obj_SetOrientation
  !! Stores the orientation of the cell, faces and edges.
END TYPE TetrahedronH1FE_

!----------------------------------------------------------------------------
!                                                    TetrahedronH1FEPointer_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-29
! summary: Pointer wrapper for `TetrahedronH1FE_`
!
! Holds one pointer, `ptr`, to a `TetrahedronH1FE_` object. Use it to
! build arrays of pointers to elements of different types.
!
! The wrapper does not own its target. Deallocate the target yourself.
!
TYPE :: TetrahedronH1FEPointer_
  CLASS(TetrahedronH1FE_), POINTER :: ptr => NULL()
  !! Pointer to the element; null at start
END TYPE TetrahedronH1FEPointer_

!----------------------------------------------------------------------------
!                                                 GetQuadraturePoints@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-09-05
! summary: Gets the quadrature points of the tetrahedron
!
! Returns the quadrature points of the reference tetrahedron. The
! quadrature options of the element choose the rule; see
! [[QuadratureOpt_:Tetrahedron_GetQuadraturePoints]].
!
! Changes:
!
! - 2026-12-17: implemented; it was a placeholder.
!
! Examples
!
! - [test 1](|classes|TetrahedronH1FE/examples/TetrahedronH1LagrangeFE_BaseGetQuadraturePoints_test_1.F90)
!
! See also: [[AbstractFE_]]

INTERFACE
  MODULE SUBROUTINE obj_GetQuadraturePoints(obj, quad)
    CLASS(TetrahedronH1FE_), INTENT(INOUT) :: obj
    !! Finite element object of the declared class.
    TYPE(QuadraturePoint_), INTENT(INOUT) :: quad
    !! Quadrature points on the reference tetrahedron.
    !! Rows 1 to 3 are the coordinates and row 4 is the weight.
  END SUBROUTINE obj_GetQuadraturePoints
END INTERFACE

!----------------------------------------------------------------------------
!                                  GetFacetQuadraturePoints@QuadratureMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-09-05
! summary: Gets the quadrature points on a tetrahedron facet
!
! Returns the quadrature points on one facet of the reference
! tetrahedron. A facet of a tetrahedron is a triangle. The points come in
! two forms, in cell and in facet coordinates. The facets are numbered as
! in the mesh; see [[QuadratureOpt_:Tetrahedron_GetFacetQuadraturePoints]].
!
! Changes:
!
! - 2026-12-17: implemented; it was a placeholder.
!
! Examples
!
! - [test 1](|classes|TetrahedronH1FE/examples/TetrahedronH1LagrangeFE_BaseGetFacetQuadraturePoints_test_1.F90)
!
! See also: [[AbstractFE_]]

INTERFACE
  MODULE SUBROUTINE obj_GetFacetQuadraturePoints(obj, quad, facetQuad, &
                                                 localFaceNumber)
    CLASS(TetrahedronH1FE_), INTENT(INOUT) :: obj
    !! Finite element object of the declared class.
    TYPE(QuadraturePoint_), INTENT(INOUT) :: quad
    !! Facet points in reference tetrahedron coordinates.
    !! Row 4 holds the weights of the reference triangle.
    TYPE(QuadraturePoint_), INTENT(INOUT) :: facetQuad
    !! The same points on the reference triangle; row 3 holds the weights.
    INTEGER(I4B), INTENT(IN) :: localFaceNumber
    !! Local facet number, from 1 to 4.
  END SUBROUTINE obj_GetFacetQuadraturePoints
END INTERFACE

!----------------------------------------------------------------------------
!                                                         SetOrder@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-17
! summary: Sets the quadrature order of the tetrahedron
!
! Sets the order of the quadrature rule. A tetrahedron rule has one order
! for all directions. The routine uses the first value that is present:
! `order(1)`, `order1`, `order2` or `order3`.
!
! @note
! Give at least one argument. Debug builds report an error otherwise.
! @endnote
!
! Changes:
!
! - 2026-12-17: implemented; it was a placeholder.
!
! Examples
!
! - [test 1](|classes|TetrahedronH1FE/examples/TetrahedronH1LagrangeFE_BaseSetQuadratureOrder_test_1.F90)
!
! See also: [[AbstractFE_]]

INTERFACE
  MODULE SUBROUTINE obj_SetQuadratureOrder(obj, order, order1, order2, order3)
    CLASS(TetrahedronH1FE_), INTENT(INOUT) :: obj
    !! Finite element object of the declared class.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: order(:)
    !! Quadrature orders, one for each direction. Only `order(1)` is used.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: order1
    !! Quadrature order in direction 1.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: order2
    !! Quadrature order in direction 2.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: order3
    !! Quadrature order in direction 3.
  END SUBROUTINE obj_SetQuadratureOrder
END INTERFACE

!----------------------------------------------------------------------------
!                                                   SetQuadratureType@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-17
! summary: Sets the quadrature type of the tetrahedron
!
! Sets the type of the quadrature rule. A tetrahedron rule has one type
! for all directions. The routine uses the first value that is present:
! `quadratureType(1)`, `quadratureType1`, `quadratureType2` or
! `quadratureType3`.
!
! @note
! Give at least one argument. Debug builds report an error otherwise.
! The tetrahedron rules of easifemBase do not use the type; it is stored
! for the other routines of the element.
! @endnote
!
! Changes:
!
! - 2026-12-17: implemented; it was a placeholder.
!
! Examples
!
! - [test 1](|classes|TetrahedronH1FE/examples/TetrahedronH1LagrangeFE_BaseSetQuadratureType_test_1.F90)
!
! See also: [[AbstractFE_]]

INTERFACE
  MODULE SUBROUTINE obj_SetQuadratureType( &
    obj, quadratureType, quadratureType1, quadratureType2, quadratureType3)
    CLASS(TetrahedronH1FE_), INTENT(INOUT) :: obj
    !! Finite element object of the declared class.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: quadratureType(:)
    !! Quadrature type codes, one for each direction. Only the first
    !! entry is used.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: quadratureType1
    !! Quadrature type code in direction 1.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: quadratureType2
    !! Quadrature type code in direction 2.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: quadratureType3
    !! Quadrature type code in direction 3.
  END SUBROUTINE obj_SetQuadratureType
END INTERFACE

!----------------------------------------------------------------------------
!                                        GetTotalInterpolationPoints@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-09-05
! summary: Gets the number of interpolation points
!
! Returns the number of interpolation points of a tetrahedron of order
! `order(1)`, that is `(p + 1)(p + 2)(p + 3) / 6`. For the point type
! `Center` it returns 1.
!
! Changes:
!
! - 2026-12-17: implemented; it was a placeholder.
!
! Returns:
!   ans : INTEGER(I4B) - number of interpolation points
!
! Examples
!
! - [test 1](|classes|TetrahedronH1FE/examples/TetrahedronH1LagrangeFE_BaseGetTotalInterpolationPoints_test_1.F90)
!
! See also: [[AbstractFE_]]

INTERFACE
  MODULE FUNCTION obj_GetTotalInterpolationPoints( &
    obj, order, ipType) RESULT(ans)
    CLASS(TetrahedronH1FE_), INTENT(INOUT) :: obj
    !! Finite element object of the declared class.
    INTEGER(I4B), INTENT(IN) :: order(:)
    !! Polynomial orders of the points. Only `order(1)` is used.
    INTEGER(I4B), INTENT(IN) :: ipType(:)
    !! Interpolation point type codes, from `TypeInterpolationOpt`. Only
    !! `ipType(1)` is used.
    INTEGER(I4B) :: ans
    !! Number of interpolation points.
  END FUNCTION obj_GetTotalInterpolationPoints
END INTERFACE

!----------------------------------------------------------------------------
!                                              GetInterpolationPoints@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-09-05
! summary: Gets the interpolation points of a tetrahedron
!
! Returns the interpolation points of order `order(1)` on the tetrahedron
! with vertices `xij(1:3, 1:4)`. The points are in the `"VEFC"` order:
! vertices, edges, faces, cell. `ipType(1)` selects the point family, and
! `alpha(1)`, `beta(1)` and `lambda(1)` are its parameters.
! The defaults are 0, 0 and 0.5.
!
! For `order(1) = 0` the routine returns the centroid of the vertices.
!
! @note
! `xij` needs at least 3 rows and 4 columns. Debug builds report an error
! otherwise.
! @endnote
!
! Changes:
!
! - 2026-12-17: implemented; it was a placeholder.
!
! Examples
!
! - [test 1](|classes|TetrahedronH1FE/examples/TetrahedronH1LagrangeFE_BaseGetInterpolationPoints_test_1.F90)
!
! See also: [[AbstractFE_]]

INTERFACE
  MODULE SUBROUTINE obj_GetInterpolationPoints( &
    obj, xij, ans, nrow, ncol, order, ipType, alpha, beta, lambda)
    CLASS(TetrahedronH1FE_), INTENT(INOUT) :: obj
    !! Finite element object of the declared class.
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! Physical geometry-node coordinates; coordinate directions are rows.
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! Coordinate output; use ans(1:nrow,1:ncol); supply enough buffer space.
    INTEGER(I4B), INTENT(OUT) :: nrow
    !! Number of active coordinate rows written to ans.
    INTEGER(I4B), INTENT(OUT) :: ncol
    !! Number of active coordinate columns written to ans.
    INTEGER(I4B), INTENT(IN) :: order(:)
    !! Polynomial degree; scalar or directional input as declared.
    INTEGER(I4B), INTENT(IN) :: ipType(:)
    !! Interpolation point type code; use TypeInterpolationOpt constants.
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha(:)
    !! Jacobi alpha parameters by reference direction.
    REAL(DFP), OPTIONAL, INTENT(IN) :: beta(:)
    !! Jacobi beta parameters by reference direction.
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda(:)
    !! Ultraspherical parameters by reference direction.
  END SUBROUTINE obj_GetInterpolationPoints
END INTERFACE

!----------------------------------------------------------------------------
!                                                    FixOrientOfNptrs@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-17
! summary: Reorder connectivity according to edge orientations
!
! Reorders the node numbers in `nptrs` so that they follow the edge
! orientations stored in the element.
!
! When the order is greater than two, each edge holds interior nodes.
! The routine reverses the interior nodes of an edge when the
! orientation of that edge is negative.
!
! From order 4 on, each face holds more than one interior node. The
! routine puts the global DOFs of each face in the order of its local
! nodes, using the face orientation. Afterwards, `nptrs(j)` is the
! global DOF of local node `j`.
!
! The vertex and cell entries stay unchanged.
!
! Changes:
!   - 2026-12-17: Reorders the face nodes from order 4 on.
!
! @note
! Call `SetOrientation` first to store the orientations.
! @endnote
!
! Examples
!
! - [test 1](|classes|TetrahedronH1LagrangeFE/examples/TetrahedronH1LagrangeFE_Orientation_test_1.F90)
!
! See also: [[TetrahedronH1FE_:SetOrientation]]

INTERFACE
  MODULE SUBROUTINE obj_FixOrientOfNptrs(obj, nptrs, tsize)
    CLASS(TetrahedronH1FE_), INTENT(INOUT) :: obj
    !! Finite element object.
    INTEGER(I4B), INTENT(INOUT) :: nptrs(:)
    !! Node numbers of the element, reordered on return.
    !! Only the first `tsize` entries are used.
    INTEGER(I4B), INTENT(IN) :: tsize
    !! Number of active entries in `nptrs`.
  END SUBROUTINE obj_FixOrientOfNptrs
END INTERFACE

!----------------------------------------------------------------------------
!                                                      SetOrientation@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-17
! summary: Set topology-specific orientation data
!
! Stores the orientation of the cell, the faces and the edges of the
! element in its basis options.
!
! Each part is optional. The routine stores only the parts you pass.
! `FixOrientOfNptrs` and the shape data routines later use these values.
!
! The check requested by `errCheck` applies to the cell, face and edge
! data.
!
! Examples
!
! - [test 1](|classes|TetrahedronH1LagrangeFE/examples/TetrahedronH1LagrangeFE_Orientation_test_1.F90)
!
! See also: [[TetrahedronH1FE_:FixOrientOfNptrs]]

INTERFACE
  MODULE SUBROUTINE obj_SetOrientation( &
    obj, cellOrient, faceOrient, edgeOrient, tCell, tFace, tEdge, errCheck)
    CLASS(TetrahedronH1FE_), INTENT(INOUT) :: obj
    !! Finite element object.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: cellOrient(:)
    !! Orientation data of the cell, first `tCell` entries are used.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: faceOrient(:, :)
    !! Orientation data of the faces, one column per face.
    !! The first `tFace` columns are used.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: edgeOrient(:)
    !! Orientation data of the edges, first `tEdge` entries are used.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: tCell
    !! Number of active entries in `cellOrient`.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: tFace
    !! Number of active columns in `faceOrient`.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: tEdge
    !! Number of active entries in `edgeOrient`.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: errCheck
    !! If true, the input is checked. The check is active in debug builds
    !! only.
  END SUBROUTINE obj_SetOrientation
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE TetrahedronH1FE_Class
