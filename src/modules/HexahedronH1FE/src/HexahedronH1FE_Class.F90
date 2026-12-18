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
! summary: HexahedronH1FE public interfaces
!
! Defines the finite element type, its pointer wrapper and the procedures
! declared in this module. Implementations reside in the corresponding
! submodule.
!
MODULE HexahedronH1FE_Class
USE AbstractFE_Class, ONLY: AbstractFE_
USE BaseType, ONLY: QuadraturePoint_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: LGT

IMPLICIT NONE

PRIVATE

PUBLIC :: HexahedronH1FE_
PUBLIC :: HexahedronH1FEPointer_

!----------------------------------------------------------------------------
!                                                           HexahedronH1FE_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-29
! summary: HexahedronH1FE finite element interfaces
!
! Base type of the H1 finite elements on a hexahedron. It extends
! `AbstractFE_` and adds no data components. It implements the
! quadrature and interpolation point bindings for a hexahedron.
! The type is abstract. Use a concrete Lagrange or hierarchical type.
!
! Changes:
!
! - 2026-12-18: the quadrature and interpolation point bindings work;
!   they were placeholders.
! - 2026-12-18: add `FixOrientOfNptrs` and `SetOrientation`.
!
! Examples
!
! - [test 1](|classes|HexahedronH1FE/examples/HexahedronH1LagrangeFE_BaseGetQuadraturePoints_test_1.F90)
!
! See also: [[AbstractFE_]]
!
TYPE, ABSTRACT, EXTENDS(AbstractFE_) :: HexahedronH1FE_
CONTAINS
  PROCEDURE, PUBLIC, PASS(obj) :: GetQuadraturePoints => &
    obj_GetQuadraturePoints
  !! Get Quadrature Points.
  PROCEDURE, PUBLIC, PASS(obj) :: &
    GetFacetQuadraturePoints => obj_GetFacetQuadraturePoints
  !! Get Facet Quadrature Points.
  PROCEDURE, PUBLIC, PASS(obj) :: SetQuadratureOrder => &
    obj_SetQuadratureOrder
  !! Set Quadrature Order.
  PROCEDURE, PUBLIC, PASS(obj) :: SetQuadratureType => &
    obj_SetQuadratureType
  !! Set Quadrature Type.
  PROCEDURE, PUBLIC, PASS(obj) :: GetInterpolationPoints => &
    obj_GetInterpolationPoints
  !! Get Interpolation Points.
  PROCEDURE, PUBLIC, PASS(obj) :: &
    GetTotalInterpolationPoints => obj_GetTotalInterpolationPoints
  !! Get Total Interpolation Points.
  PROCEDURE, PUBLIC, PASS(obj) :: FixOrientOfNptrs => obj_FixOrientOfNptrs
  !! Reorders the node numbers according to the edge orientations.
  PROCEDURE, PUBLIC, PASS(obj) :: SetOrientation => obj_SetOrientation
  !! Stores the orientation of the cell, faces and edges.
END TYPE HexahedronH1FE_

!----------------------------------------------------------------------------
!                                                    HexahedronH1FEPointer_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-29
! summary: Nullable HexahedronH1FE pointer wrapper
!
! Holds a pointer to a `HexahedronH1FE_`. It is useful for arrays of
! pointers.
! The wrapper does not own its target. Keep another reference to the
! target if you must deallocate it.
!
TYPE :: HexahedronH1FEPointer_
  CLASS(HexahedronH1FE_), POINTER :: ptr => NULL()
  !! pointer to the element; null by default
END TYPE HexahedronH1FEPointer_

!----------------------------------------------------------------------------
!                                                 GetQuadraturePoints@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-09-05
! summary: Gets the quadrature points of the hexahedron
!
! Returns the quadrature points of the reference hexahedron. The
! quadrature options of the element choose the rule; see
! [[QuadratureOpt_:Hexahedron_GetQuadraturePoints]].
!
! Changes:
!
! - 2026-12-18: implemented; it was a placeholder.
!
! Examples
!
! - [test 1](|classes|HexahedronH1FE/examples/HexahedronH1LagrangeFE_BaseGetQuadraturePoints_test_1.F90)
!
! See also: [[AbstractFE_]]

INTERFACE
  MODULE SUBROUTINE obj_GetQuadraturePoints(obj, quad)
    CLASS(HexahedronH1FE_), INTENT(INOUT) :: obj
    !! Finite element object of the declared class.
    TYPE(QuadraturePoint_), INTENT(INOUT) :: quad
    !! Quadrature points on the reference hexahedron.
    !! Rows 1 to 3 are the coordinates and row 4 is the weight.
  END SUBROUTINE obj_GetQuadraturePoints
END INTERFACE

!----------------------------------------------------------------------------
!                                  GetFacetQuadraturePoints@QuadratureMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-09-05
! summary: Gets the quadrature points on a hexahedron facet
!
! Returns the quadrature points on one facet of the reference
! hexahedron. A facet of a hexahedron is a quadrangle. The points come in
! two forms, in cell and in facet coordinates. The facets are numbered as
! in the mesh; see [[QuadratureOpt_:Hexahedron_GetFacetQuadraturePoints]].
!
! Changes:
!
! - 2026-12-18: implemented; it was a placeholder.
!
! Examples
!
! - [test 1](|classes|HexahedronH1FE/examples/HexahedronH1LagrangeFE_BaseGetFacetQuadraturePoints_test_1.F90)
!
! See also: [[AbstractFE_]]

INTERFACE
  MODULE SUBROUTINE obj_GetFacetQuadraturePoints(obj, quad, facetQuad, &
                                                 localFaceNumber)
    CLASS(HexahedronH1FE_), INTENT(INOUT) :: obj
    !! Finite element object of the declared class.
    TYPE(QuadraturePoint_), INTENT(INOUT) :: quad
    !! Facet points in reference hexahedron coordinates.
    !! Row 4 holds the weights of the reference quadrangle.
    TYPE(QuadraturePoint_), INTENT(INOUT) :: facetQuad
    !! The same points on the reference quadrangle; row 3 holds the
    !! weights.
    INTEGER(I4B), INTENT(IN) :: localFaceNumber
    !! Local facet number, from 1 to 6.
  END SUBROUTINE obj_GetFacetQuadraturePoints
END INTERFACE

!----------------------------------------------------------------------------
!                                                         SetOrder@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-17
! summary: Sets the quadrature order of the hexahedron
!
! Sets the order of the quadrature rule in the three directions.
! [[QuadratureOpt_:Hexahedron_SetOrder]] describes how the arguments set
! the directions. If no argument is present, nothing changes.
!
! Changes:
!
! - 2026-12-18: implemented; it was a placeholder.
!
! Examples
!
! - [test 1](|classes|HexahedronH1FE/examples/HexahedronH1LagrangeFE_BaseSetQuadratureOrder_test_1.F90)
!
! See also: [[AbstractFE_]]

INTERFACE
  MODULE SUBROUTINE obj_SetQuadratureOrder(obj, order, order1, order2, order3)
    CLASS(HexahedronH1FE_), INTENT(INOUT) :: obj
    !! Finite element object of the declared class.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: order(:)
    !! Quadrature orders, one entry or one for each direction.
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
! summary: Sets the quadrature type of the hexahedron
!
! Sets the type of the quadrature rule in the three directions.
! [[QuadratureOpt_:Hexahedron_SetQuadratureType]] describes how the
! arguments set the directions. If no argument is present, nothing
! changes.
!
! Changes:
!
! - 2026-12-18: implemented; it was a placeholder.
!
! Examples
!
! - [test 1](|classes|HexahedronH1FE/examples/HexahedronH1LagrangeFE_BaseSetQuadratureType_test_1.F90)
!
! See also: [[AbstractFE_]]

INTERFACE
  MODULE SUBROUTINE obj_SetQuadratureType( &
    obj, quadratureType, quadratureType1, quadratureType2, quadratureType3)
    CLASS(HexahedronH1FE_), INTENT(INOUT) :: obj
    !! Finite element object of the declared class.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: quadratureType(:)
    !! Quadrature type codes, one entry or one for each direction.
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
! Returns the number of interpolation points of a hexahedron with the
! orders `p`, `q` and `r` in the three directions, that is
! `(p + 1)(q + 1)(r + 1)`. If `order` has fewer than three entries, the
! last entry serves the remaining directions. For the point type
! `Center` it returns 1.
!
! Changes:
!
! - 2026-12-18: implemented; it was a placeholder.
!
! Returns:
!   ans : INTEGER(I4B) - number of interpolation points
!
! Examples
!
! - [test 1](|classes|HexahedronH1FE/examples/HexahedronH1LagrangeFE_BaseGetTotalInterpolationPoints_test_1.F90)
!
! See also: [[AbstractFE_]]

INTERFACE
  MODULE FUNCTION obj_GetTotalInterpolationPoints( &
    obj, order, ipType) RESULT(ans)
    CLASS(HexahedronH1FE_), INTENT(INOUT) :: obj
    !! Finite element object of the declared class.
    INTEGER(I4B), INTENT(IN) :: order(:)
    !! Polynomial orders, one entry or one for each direction.
    INTEGER(I4B), INTENT(IN) :: ipType(:)
    !! Interpolation point type codes, from `TypeInterpolationOpt`. Only
    !! `ipType(1)` is checked for `Center`.
    INTEGER(I4B) :: ans
    !! Number of interpolation points.
  END FUNCTION obj_GetTotalInterpolationPoints
END INTERFACE

!----------------------------------------------------------------------------
!                                              GetInterpolationPoints@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-09-05
! summary: Gets the interpolation points of a hexahedron
!
! Writes the interpolation points of the hexahedron `xij` to
! `ans(1:nrow, 1:ncol)`. The points are in the `"VEFC"` layout: the
! eight vertices first, then the edge, face and cell points.
!
! Each direction has its own order, point type and Jacobi parameters.
! If an argument has fewer than three entries, its last entry serves the
! remaining directions. If all orders are zero, the result is the
! centroid of the eight vertices.
!
! @note
! `xij` needs 3 rows and 8 columns. Debug builds report an error
! otherwise.
! @endnote
!
! Changes:
!
! - 2026-12-18: implemented; it was a placeholder.
!
! Examples
!
! - [test 1](|classes|HexahedronH1FE/examples/HexahedronH1LagrangeFE_BaseGetInterpolationPoints_test_1.F90)
!
! See also: [[AbstractFE_:GetInterpolationPoints]]

INTERFACE
  MODULE SUBROUTINE obj_GetInterpolationPoints( &
    obj, xij, ans, nrow, ncol, order, ipType, alpha, beta, lambda)
    CLASS(HexahedronH1FE_), INTENT(INOUT) :: obj
    !! Finite element object of the declared class.
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! Coordinates of the eight vertices, one column per vertex.
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! Interpolation points, one column per point. It needs at least
    !! 3 rows and `(p + 1)(q + 1)(r + 1)` columns.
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
! date: 2026-12-18
! summary: Reorder connectivity according to edge orientations
!
! Reorders the node numbers in `nptrs` so that they follow the edge
! orientations stored in the element; see
! [[BasisOpt_:Hexahedron_FixOrientOfNptrs]].
!
! When an order is greater than two, an edge holds more than one interior
! node. The routine reverses the interior nodes of an edge when the
! orientation of that edge is negative. Afterwards, `nptrs(j)` is the
! global DOF of local node `j` for every vertex and edge node.
!
! @note
! Call `SetOrientation` first to store the orientations.
! The interior nodes of a face are not reordered for the face orientation
! yet. This matters from order 3 on, when a face holds more than one
! interior node.
! @endnote
!
! Examples
!
! - [test 1](|classes|HexahedronH1LagrangeFE/examples/HexahedronH1LagrangeFE_Orientation_test_1.F90)
!
! See also: [[HexahedronH1FE_:SetOrientation]]

INTERFACE
  MODULE SUBROUTINE obj_FixOrientOfNptrs(obj, nptrs, tsize)
    CLASS(HexahedronH1FE_), INTENT(INOUT) :: obj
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
! date: 2026-12-18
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
! - [test 1](|classes|HexahedronH1LagrangeFE/examples/HexahedronH1LagrangeFE_Orientation_test_1.F90)
!
! See also: [[HexahedronH1FE_:FixOrientOfNptrs]]

INTERFACE
  MODULE SUBROUTINE obj_SetOrientation( &
    obj, cellOrient, faceOrient, edgeOrient, tCell, tFace, tEdge, errCheck)
    CLASS(HexahedronH1FE_), INTENT(INOUT) :: obj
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

END MODULE HexahedronH1FE_Class
