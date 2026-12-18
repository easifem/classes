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
! summary: QuadrangleH1FE public interfaces
!
! Defines the finite element type, its pointer wrapper and the procedures
! declared in this module. Implementations reside in the corresponding
! submodule.
!
MODULE QuadrangleH1FE_Class
USE AbstractFE_Class, ONLY: AbstractFE_
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: ElemShapeData_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: LGT
USE UserFunction_Class, ONLY: UserFunction_
IMPLICIT NONE
PRIVATE

PUBLIC :: QuadrangleH1FE_
PUBLIC :: QuadrangleH1FEPointer_

!----------------------------------------------------------------------------
!                                                            QuadrangleH1FE_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-29
! summary: Abstract base type of H1 finite elements on a quadrangle
!
! Extends `AbstractFE_` and adds no data components. It inherits the
! state and the basis options of its parent.
!
! The type holds the methods shared by all quadrangle H1 elements.
! These are quadrature, interpolation points, facet projection and
! orientation.
!
! @note
! This type is abstract. Use a concrete Lagrange or hierarchical
! extension, such as `QuadrangleH1LagrangeFE_`.
! @endnote
!
! Examples
!
! - [test 1](|classes|QuadrangleH1LagrangeFE/examples/QuadrangleH1LagrangeFE_Quadrature_test_1.F90)
!   quadrature order, type and points
!
TYPE, ABSTRACT, EXTENDS(AbstractFE_) :: QuadrangleH1FE_
CONTAINS
  ! Deferred methods from AbstractFE_
  !@Methods
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: GetQuadraturePoints => &
    obj_GetQuadraturePoints
  !! Gets the quadrature points of the cell.
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: &
    GetFacetQuadraturePoints => obj_GetFacetQuadraturePoints
  !! Gets the quadrature points of one local facet.
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: SetQuadratureOrder => &
    obj_SetQuadratureOrder
  !! Sets the quadrature accuracy.
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: SetQuadratureType => &
    obj_SetQuadratureType
  !! Sets the quadrature rule types.
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: &
    GetTotalInterpolationPoints => obj_GetTotalInterpolationPoints
  !! Returns the number of interpolation points.
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: GetInterpolationPoints => &
    obj_GetInterpolationPoints
  !! Gets the interpolation points in physical space.
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: &
    GetFacetDOFValueFromConstant => obj_GetFacetDOFValueFromConstant
  !! Gets the DOF values of the constant 1 on one edge.
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: &
    GetFacetDOFValueFromSTFunc => obj_GetFacetDOFValueFromSTFunc
  !! Gets the DOF values of a user function on one edge.
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: &
    GetSTFacetDOFValueFromSTFunc => obj_GetSTFacetDOFValueFromSTFunc
  !! Gets the space-time DOF values of a user function on one edge.
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: &
    GetSTFacetDOFValueFromConstant => obj_GetSTFacetDOFValueFromConstant
  !! Gets the space-time DOF values of the constant 1 on one edge.

  ! Overridable methods
  PROCEDURE, PUBLIC, PASS(obj) :: FixOrientOfNptrs => &
    obj_FixOrientOfNptrs
  !! Reorders the node numbers by the edge orientations.
  PROCEDURE, PUBLIC, PASS(obj) :: SetOrientation => &
    obj_SetOrientation
  !! Sets the cell, face and edge orientation data.
END TYPE QuadrangleH1FE_

!----------------------------------------------------------------------------
!                                                     QuadrangleH1FEPointer_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-29
! summary: Pointer wrapper for QuadrangleH1FE_
!
! Holds one pointer to a `QuadrangleH1FE_` object. This lets you build
! arrays of such pointers.
!
! The component `ptr` is a polymorphic pointer. It is null by default.
! The wrapper does not own its target. Keep another reference to the target
! if you need to deallocate it later.
!
TYPE :: QuadrangleH1FEPointer_
  CLASS(QuadrangleH1FE_), POINTER :: ptr => NULL()
END TYPE QuadrangleH1FEPointer_

!----------------------------------------------------------------------------
!                                                 GetQuadraturePoints@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-09-05
! summary: Gets the quadrature points of the cell
!
! Fills `quad` with the quadrature points of the reference quadrangle.
! The points follow the quadrature options stored in `obj`.
!
! Examples
!
! - [test 1](|classes|QuadrangleH1LagrangeFE/examples/QuadrangleH1LagrangeFE_Quadrature_test_1.F90)
! - [test 2](|classes|QuadrangleH1LagrangeFE/examples/QuadrangleH1LagrangeFE_Shapes_test_1.F90)
!   with the Lagrange element
! - [test 3](|classes|QuadrangleH1HierarchicalFE/examples/QuadrangleH1HierarchicalFE_Shapes_test_1.F90)
!   with the hierarchical element
!
! See also: [[QuadrangleH1FE_:SetQuadratureOrder]],
! [[QuadrangleH1FE_:GetFacetQuadraturePoints]]

INTERFACE
  MODULE SUBROUTINE obj_GetQuadraturePoints(obj, quad)
    CLASS(QuadrangleH1FE_), INTENT(INOUT) :: obj
    !! Finite element object.
    TYPE(QuadraturePoint_), INTENT(INOUT) :: quad
    !! Quadrature points of the reference quadrangle.
  END SUBROUTINE obj_GetQuadraturePoints
END INTERFACE

!----------------------------------------------------------------------------
!                                            GetFacetQuadraturePoints@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-09-05
! summary: Gets the quadrature points of one local facet
!
! Returns two matching sets of quadrature points for the edge
! `localFaceNumber` of the reference quadrangle.
!
! 1. `quad` holds the points in the coordinates of the cell.
! 2. `facetQuad` holds the same points in the coordinates of the facet.
!
! Examples
!
! - [test 1](|classes|QuadrangleH1LagrangeFE/examples/QuadrangleH1LagrangeFE_Quadrature_test_1.F90)
! - [test 2](|classes|QuadrangleH1LagrangeFE/examples/QuadrangleH1LagrangeFE_Shapes_test_1.F90)
!   with the Lagrange element
! - [test 3](|classes|QuadrangleH1HierarchicalFE/examples/QuadrangleH1HierarchicalFE_Shapes_test_1.F90)
!   with the hierarchical element
!
! See also: [[QuadrangleH1FE_:GetQuadraturePoints]]

INTERFACE
  MODULE SUBROUTINE obj_GetFacetQuadraturePoints(obj, quad, facetQuad, &
                                                 localFaceNumber)
    CLASS(QuadrangleH1FE_), INTENT(INOUT) :: obj
    !! Finite element object.
    TYPE(QuadraturePoint_), INTENT(INOUT) :: quad
    !! Quadrature points on the facet, in the coordinates of the cell.
    TYPE(QuadraturePoint_), INTENT(INOUT) :: facetQuad
    !! Same points, in the coordinates of the facet.
    INTEGER(I4B), INTENT(IN) :: localFaceNumber
    !! Local facet number, starting from 1.
  END SUBROUTINE obj_GetFacetQuadraturePoints
END INTERFACE

!----------------------------------------------------------------------------
!                                                         SetOrder@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-17
! summary: Sets the quadrature accuracy of the element
!
! Sets the accuracy of the quadrature rule of the quadrangle.
! Give either `order` or the pair `order1` and `order2`.
!
! If `order` has one entry, both directions use it. If `order` has two
! entries, they are the accuracies in direction 1 and direction 2.
!
! This routine does not change the polynomial degree of the element.
!
! @note
! The argument `order3` is not used. It exists only for the
! common interface of the finite element types.
! @endnote
!
! Examples
!
! - [test 1](|classes|QuadrangleH1LagrangeFE/examples/QuadrangleH1LagrangeFE_Quadrature_test_1.F90)
!
! See also: [[QuadrangleH1FE_:GetQuadraturePoints]],
! [[QuadrangleH1FE_:SetQuadratureType]]

INTERFACE
  MODULE SUBROUTINE obj_SetQuadratureOrder(obj, order, order1, order2, order3)
    CLASS(QuadrangleH1FE_), INTENT(INOUT) :: obj
    !! Finite element object.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: order(:)
    !! Quadrature accuracy. Size 1 sets both directions; size 2 sets each.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: order1
    !! Quadrature accuracy in direction 1.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: order2
    !! Quadrature accuracy in direction 2.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: order3
    !! Not used.
  END SUBROUTINE obj_SetQuadratureOrder
END INTERFACE

!----------------------------------------------------------------------------
!                                                  SetQuadratureType@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-17
! summary: Sets the quadrature rule types of the element
!
! Sets the type of the quadrature rule in each direction of the
! reference quadrangle.
! Give either `quadratureType`, or `quadratureType1` and
! `quadratureType2`.
!
! This routine does not change the quadrature accuracy.
!
! @note
! The argument `quadratureType3` is not used. It exists only for the
! common interface of the finite element types.
! @endnote
!
! Examples
!
! - [test 1](|classes|QuadrangleH1LagrangeFE/examples/QuadrangleH1LagrangeFE_Quadrature_test_1.F90)
!
! See also: [[QuadrangleH1FE_:SetQuadratureOrder]],
! [[QuadrangleH1FE_:GetQuadraturePoints]]

INTERFACE
  MODULE SUBROUTINE obj_SetQuadratureType( &
    obj, quadratureType, quadratureType1, quadratureType2, quadratureType3)
    CLASS(QuadrangleH1FE_), INTENT(INOUT) :: obj
    !! Finite element object.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: quadratureType(:)
    !! Quadrature types. Entry 1 is for direction 1, entry 2 for direction 2.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: quadratureType1
    !! Quadrature type in direction 1.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: quadratureType2
    !! Quadrature type in direction 2.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: quadratureType3
    !! Not used.
  END SUBROUTINE obj_SetQuadratureType
END INTERFACE

!----------------------------------------------------------------------------
!                                          GetTotalInterpolationPoints@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-09-05
! summary: Returns the number of interpolation points of the quadrangle
!
! Returns the number of interpolation points for the given degrees.
! The count is the product of the point counts of the two line
! directions.
!
! If `order` has one entry, both directions use it. If it has two
! entries, they are the degrees in direction 1 and direction 2.
!
! The count does not depend on `ipType`.
!
! Returns:
!   ans : INTEGER(I4B) - number of interpolation points
!
! Examples
!
! - [test 1](|classes|QuadrangleH1FE/examples/GetInterpolationPoints_test_1.F90)
!   degrees 1 and 2 give 6 points
! - [test 2](|classes|QuadrangleH1LagrangeFE/examples/QuadrangleH1LagrangeFE_Interpolation_test_1.F90)
!   degree 2 gives 9 points
!
! See also: [[QuadrangleH1FE_:GetInterpolationPoints]]

INTERFACE
  MODULE FUNCTION obj_GetTotalInterpolationPoints(obj, order, ipType) &
    RESULT(ans)
    CLASS(QuadrangleH1FE_), INTENT(INOUT) :: obj
    !! Finite element object.
    INTEGER(I4B), INTENT(IN) :: order(:)
    !! Polynomial degrees. Entry 1 is for direction 1, entry 2 for 2.
    INTEGER(I4B), INTENT(IN) :: ipType(:)
    !! Interpolation point types. This argument is not used.
    INTEGER(I4B) :: ans
    !! Number of interpolation points.
  END FUNCTION obj_GetTotalInterpolationPoints
END INTERFACE

!----------------------------------------------------------------------------
!                                               GetInterpolationPoints@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-09-05
! summary: Gets the interpolation points of a quadrangle in physical space
!
! Computes the interpolation points of a quadrangle with the given
! corner coordinates.
! The routine writes the points to `ans(1:nrow, 1:ncol)`. Each column is
! one point. The order is vertices first, then edges, then the cell
! interior.
!
! If `order` has one entry, both directions use it. If it has two
! entries, they are the degrees in direction 1 and direction 2. The same
! rule holds for `ipType`, `alpha`, `beta` and `lambda`.
!
! If all entries of `order` are zero, the routine returns one point. This
! point is the mean of the columns of `xij`. In this case `nrow` is
! `SIZE(xij, 1)` and `ncol` is 1.
!
! If you do not give `alpha`, `beta` or `lambda`, the routine uses
! 0.0, 0.0 and 0.5.
!
! @note
! `ans` must be large enough for the points. Use
! [[QuadrangleH1FE_:GetTotalInterpolationPoints]] to get the count.
! @endnote
!
! Changes:
!   - 2026-10-30: Return the centroid for a constant element.
!
! Examples
!
! - [test 1](|classes|QuadrangleH1FE/examples/GetInterpolationPoints_test_1.F90)
!   degree 0 gives the centroid; degrees 1 and 2 give 6 points
! - [test 2](|classes|QuadrangleH1LagrangeFE/examples/QuadrangleH1LagrangeFE_Interpolation_test_1.F90)
!   degree 2
!
! See also: [[QuadrangleH1FE_:GetTotalInterpolationPoints]]

INTERFACE
  MODULE SUBROUTINE obj_GetInterpolationPoints( &
    obj, xij, ans, nrow, ncol, order, ipType, alpha, beta, lambda)
    CLASS(QuadrangleH1FE_), INTENT(INOUT) :: obj
    !! Finite element object.
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! Coordinates of the corners. Each column is one corner.
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! Interpolation points. Each column is one point.
    !! The routine fills `ans(1:nrow, 1:ncol)`.
    INTEGER(I4B), INTENT(OUT) :: nrow
    !! Number of rows written to `ans`.
    INTEGER(I4B), INTENT(OUT) :: ncol
    !! Number of columns written to `ans`, that is the number of points.
    INTEGER(I4B), INTENT(IN) :: order(:)
    !! Polynomial degrees. Entry 1 is for direction 1, entry 2 for 2.
    INTEGER(I4B), INTENT(IN) :: ipType(:)
    !! Interpolation point types, one per direction.
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha(:)
    !! Jacobi parameter `alpha`, one per direction. Default is 0.0.
    REAL(DFP), OPTIONAL, INTENT(IN) :: beta(:)
    !! Jacobi parameter `beta`, one per direction. Default is 0.0.
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda(:)
    !! Ultraspherical parameter `lambda`, one per direction. Default is 0.5.
  END SUBROUTINE obj_GetInterpolationPoints
END INTERFACE

!----------------------------------------------------------------------------
!                                                  FixOrientOfNptrs@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-18
! summary: Reorders the node numbers of an element by its edge orientations
!
! Reverses the node numbers inside each edge of `nptrs` when the
! orientation of that edge is negative. The routine reads the
! orientations set by [[QuadrangleH1FE_:SetOrientation]].
!
! Vertex and cell-interior entries do not change.
!
! An edge changes only if it has more than one interior node. This needs
! polynomial degree 3 or higher.
!
! @note
! Discontinuous Galerkin elements, such as `QuadrangleH1DGLagrangeFE_`,
! keep `nptrs` unchanged.
! @endnote
!
! Examples
!
! - [test 1](|classes|QuadrangleH1FE/examples/FixOrientOfNptrs_test_1.F90)
!   continuous element reverses an edge; DG element keeps the order
! - [test 2](|classes|QuadrangleH1LagrangeFE/examples/QuadrangleH1LagrangeFE_Orientation_test_1.F90)
!
! See also: [[QuadrangleH1FE_:SetOrientation]]

INTERFACE
  MODULE SUBROUTINE obj_FixOrientOfNptrs(obj, nptrs, tsize)
    CLASS(QuadrangleH1FE_), INTENT(INOUT) :: obj
    !! Finite element object.
    INTEGER(I4B), INTENT(INOUT) :: nptrs(:)
    !! Node numbers of the element. The routine reorders them in place.
    INTEGER(I4B), INTENT(IN) :: tsize
    !! Number of active entries in `nptrs`.
  END SUBROUTINE obj_FixOrientOfNptrs
END INTERFACE

!----------------------------------------------------------------------------
!                                                     SetOrientation@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-07-12
! summary: Sets the orientation data of the element
!
! Stores the cell, face and edge orientations in the element. Give only
! the data you want to set.
!
! For a quadrangle, the edges are the facets. Set the orientation of
! the four edges with `faceOrient`. Then call
! [[QuadrangleH1FE_:FixOrientOfNptrs]] to apply them.
!
! The check of the edge data (`edgeOrient`) is always off. `errCheck`
! applies to the cell and face data.
!
! Examples
!
! - [test 1](|classes|QuadrangleH1FE/examples/FixOrientOfNptrs_test_1.F90)
! - [test 2](|classes|QuadrangleH1LagrangeFE/examples/QuadrangleH1LagrangeFE_Orientation_test_1.F90)
!
! See also: [[QuadrangleH1FE_:FixOrientOfNptrs]]

INTERFACE
  MODULE SUBROUTINE obj_SetOrientation( &
    obj, cellOrient, faceOrient, edgeOrient, tCell, tFace, tEdge, errCheck)
    CLASS(QuadrangleH1FE_), INTENT(INOUT) :: obj
    !! Finite element object.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: cellOrient(:)
    !! Cell orientation data.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: faceOrient(:, :)
    !! Face orientations. Column `j` holds the data of face `j`.
    !! Each face has three rows.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: edgeOrient(:)
    !! Edge orientation data.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: tCell
    !! Number of active entries in `cellOrient`.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: tFace
    !! Number of active columns in `faceOrient`.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: tEdge
    !! Number of active entries in `edgeOrient`.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: errCheck
    !! If true, the routine checks the cell and face data in debug builds.
  END SUBROUTINE obj_SetOrientation
END INTERFACE

!----------------------------------------------------------------------------
!                                                    GetFacetDOFValue@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-09-05
! summary: Gets the DOF values of the constant 1 on one edge
!
! Projects the constant function 1 onto the basis functions of one
! edge of the quadrangle. It returns the coefficients of the projection.
!
! If `onlyFaceBubble` is false, the routine returns the coefficients of
! all basis functions of the edge. This includes the two vertex
! functions.
!
! If `onlyFaceBubble` is true, the routine returns only the coefficients
! of the interior basis functions. It first subtracts the part of the
! constant that the two vertex functions carry.
!
! The routine uses `massMat`, `ipiv` and `funcValue` as work space.
!
! Examples
!
! - [test 1](|classes|QuadrangleH1LagrangeFE/examples/QuadrangleH1LagrangeFE_FacetConstant_test_1.F90)
!   `onlyFaceBubble` is false, so the coefficients are all 1
!
! See also: [[QuadrangleH1FE_:GetFacetDOFValueFromSTFunc]],
! [[QuadrangleH1FE_:GetSTFacetDOFValueFromConstant]]

INTERFACE
  MODULE SUBROUTINE obj_GetFacetDOFValueFromConstant( &
    obj, elemsd, facetElemsd, xij, localFaceNumber, ans, tsize, &
    massMat, ipiv, funcValue, onlyFaceBubble, icompo)
    CLASS(QuadrangleH1FE_), INTENT(INOUT) :: obj
    !! Finite element object.
    TYPE(ElemShapeData_), INTENT(INOUT) :: elemsd
    !! Shape data of the cell. Not used.
    TYPE(ElemShapeData_), INTENT(INOUT) :: facetElemsd
    !! Shape data of the edge at the edge quadrature points.
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! Coordinates of the corners. Not used.
    INTEGER(I4B), INTENT(IN) :: localFaceNumber
    !! Local edge number, starting from 1. Not used.
    REAL(DFP), INTENT(INOUT) :: ans(:)
    !! DOF values on the edge. The routine fills `ans(1:tsize)`.
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! Number of values written to `ans`.
    REAL(DFP), INTENT(INOUT) :: massMat(:, :)
    !! Work space for the mass matrix of the edge basis.
    INTEGER(I4B), INTENT(INOUT) :: ipiv(:)
    !! Work space for the pivots of the linear solve.
    LOGICAL(LGT), INTENT(IN) :: onlyFaceBubble
    !! If true, return only the interior DOF values of the edge.
    REAL(DFP), INTENT(INOUT) :: funcValue(:)
    !! Work space for the function values at the quadrature points.
    !! Its size must be at least `facetElemsd%nips`.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: icompo
    !! Not used.
  END SUBROUTINE obj_GetFacetDOFValueFromConstant
END INTERFACE

!----------------------------------------------------------------------------
!                                                    GetFacetDOFValue@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-09-05
! summary: Gets the DOF values of a user function on one edge
!
! Projects a user function onto the basis functions of one edge of the
! quadrangle. It evaluates the function at the edge quadrature points
! at time `times`. It returns the coefficients of the projection.
!
! The function can return a scalar or a vector. For a vector, the routine
! projects the component `icompo`. The default is component 1. A vector
! function can have any number of components.
!
! If `onlyFaceBubble` is false, the routine returns the coefficients of
! all basis functions of the edge. This includes the two vertex
! functions.
!
! If `onlyFaceBubble` is true, the routine returns only the coefficients
! of the interior basis functions. It first subtracts the part of the
! function that the two vertex functions carry.
!
! The routine uses `massMat`, `ipiv` and `funcValue` as work space.
!
! @note
! `func` takes four arguments, `(x, y, z, t)`. The routine sets the
! coordinates that the element does not use to zero.
! @endnote
!
! Changes:
!   - 2026-12-17: A vector function can have more than 10 components.
!
! Examples
!
! - [test 1](|classes|QuadrangleH1LagrangeFE/examples/QuadrangleH1LagrangeFE_FacetFunction_test_1.F90)
! - [test 2](|classes|QuadrangleH1FE/examples/GetFacetDOFValueFromSTFunc_test_1.F90)
!   vector function with 12 components
!
! See also: [[QuadrangleH1FE_:GetFacetDOFValueFromConstant]],
! [[QuadrangleH1FE_:GetSTFacetDOFValueFromSTFunc]]

INTERFACE
  MODULE SUBROUTINE obj_GetFacetDOFValueFromSTFunc( &
    obj, elemsd, facetElemsd, xij, times, localFaceNumber, func, ans, tsize, &
    massMat, ipiv, funcValue, onlyFaceBubble, icompo)
    CLASS(QuadrangleH1FE_), INTENT(INOUT) :: obj
    !! Finite element object.
    TYPE(ElemShapeData_), INTENT(INOUT) :: elemsd
    !! Shape data of the cell. Not used.
    TYPE(ElemShapeData_), INTENT(INOUT) :: facetElemsd
    !! Shape data of the edge at the edge quadrature points.
    !! Its `coord` holds the physical coordinates of the points.
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! Coordinates of the corners. Each column is one corner.
    REAL(DFP), INTENT(IN) :: times
    !! Time at which the routine evaluates the function.
    INTEGER(I4B), INTENT(IN) :: localFaceNumber
    !! Local edge number, starting from 1.
    TYPE(UserFunction_), INTENT(INOUT) :: func
    !! User function. It returns a scalar or a vector.
    REAL(DFP), INTENT(INOUT) :: ans(:)
    !! DOF values on the edge. The routine fills `ans(1:tsize)`.
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! Number of values written to `ans`.
    REAL(DFP), INTENT(INOUT) :: massMat(:, :)
    !! Work space for the mass matrix of the edge basis.
    INTEGER(I4B), INTENT(INOUT) :: ipiv(:)
    !! Work space for the pivots of the linear solve.
    REAL(DFP), INTENT(INOUT) :: funcValue(:)
    !! Work space for the function values at the quadrature points.
    !! Its size must be at least `facetElemsd%nips`.
    LOGICAL(LGT), INTENT(IN) :: onlyFaceBubble
    !! If true, return only the interior DOF values of the edge.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: icompo
    !! Component of a vector function to project. Default is 1.
    !! A scalar function ignores it.
  END SUBROUTINE obj_GetFacetDOFValueFromSTFunc
END INTERFACE

!----------------------------------------------------------------------------
!                                                    GetFacetDOFValue@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-09-05
! summary: Gets the space-time DOF values of a user function on one edge
!
! Projects a scalar user function onto the space-time basis of one edge
! of the quadrangle. The basis is the product of the edge basis in space
! and the basis of a time element.
!
! The result is a matrix `ans`. Row `i` belongs to the space function
! `i` of the edge. Column `j` belongs to the time function `j`. The
! entry `ans(i, j)` is the coefficient of their product.
!
! The routine finds the coefficients in four steps.
!
! 1. It evaluates `func` at the two edge vertices and the two time end
!    points. This gives the vertex-vertex coefficients.
! 2. It projects `func` onto the interior space functions at each time
!    end point.
! 3. It projects `func` onto the interior time functions at each vertex.
! 4. It projects the rest onto the products of the interior space and
!    time functions.
!
! The routine always subtracts the vertex parts before it projects.
! `onlyFaceBubble` selects the active rows and leaves `ans` unchanged.
! If it is true, the active rows are `3:nns`. If it is false, they are
! `1:nns`. The active columns are `1:nnt` in both cases. Here `nns` is
! the number of space functions and `nnt` is the number of time
! functions.
!
! `func` must return one value and take four arguments, `(x, y, z, t)`.
!
! If `func` lies in the discrete space, the coefficients are exact.
!
! Changes:
!   - 2026-12-08: The vertex-vertex terms were subtracted twice
!     before the interior projection. Fixed, see
!     easifem/classes#716.
!   - 2026-12-17: The interior coefficients are now correct when
!     `onlyFaceBubble` is false.
!
! Examples
!
! - [test 1](|classes|QuadrangleH1LagrangeFE/examples/QuadrangleH1LagrangeFE_SpaceTimeFacet_test_1.F90)
!   active row and column ranges
! - [test 2](|classes|QuadrangleH1LagrangeFE/examples/QuadrangleH1LagrangeFE_SpaceTimeFacet_test_2.F90)
!   a function in the discrete space is reproduced
! - [test 3](|classes|QuadrangleH1FE/examples/GetSTFacetDOFValueFromSTFunc_test_1.F90)
!   `onlyFaceBubble` is false; all rows and columns are active
!
! See also: [[QuadrangleH1FE_:GetSTFacetDOFValueFromConstant]],
! [[QuadrangleH1FE_:GetFacetDOFValueFromSTFunc]]

INTERFACE
  MODULE SUBROUTINE obj_GetSTFacetDOFValueFromSTFunc( &
    obj, elemsd, facetElemsd, timeElemsd, xij, times, localFaceNumber, &
    func, ans, nrowStart, nrowEnd, ncolStart, ncolEnd, massMat, ipiv, &
    funcValue, temp, onlyFaceBubble, icompo)
    CLASS(QuadrangleH1FE_), INTENT(INOUT) :: obj
    !! Finite element object.
    TYPE(ElemShapeData_), INTENT(INOUT) :: elemsd
    !! Shape data of the cell. Not used.
    TYPE(ElemShapeData_), INTENT(INOUT) :: facetElemsd
    !! Shape data of the edge at the edge quadrature points.
    !! Its `coord` holds the physical coordinates of the points.
    TYPE(ElemShapeData_), INTENT(INOUT) :: timeElemsd
    !! Shape data of the time element at its quadrature points.
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! Coordinates of the corners. Each column is one corner.
    REAL(DFP), INTENT(IN) :: times(:)
    !! Start and end time of the time element. The size is 2.
    INTEGER(I4B), INTENT(IN) :: localFaceNumber
    !! Local edge number, starting from 1.
    TYPE(UserFunction_), INTENT(INOUT) :: func
    !! Scalar user function of `(x, y, z, t)`.
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! Space-time DOF values. Rows are space functions, columns are time
    !! functions. Its size must be at least `nns` by `nnt`.
    INTEGER(I4B), INTENT(OUT) :: nrowStart
    !! First active row of `ans`.
    INTEGER(I4B), INTENT(OUT) :: nrowEnd
    !! Last active row of `ans`.
    INTEGER(I4B), INTENT(OUT) :: ncolStart
    !! First active column of `ans`.
    INTEGER(I4B), INTENT(OUT) :: ncolEnd
    !! Last active column of `ans`.
    REAL(DFP), INTENT(INOUT) :: massMat(:, :)
    !! Work space for the mass matrices of the projections.
    INTEGER(I4B), INTENT(INOUT) :: ipiv(:)
    !! Work space for the pivots of the linear solves.
    REAL(DFP), INTENT(INOUT) :: funcValue(:, :)
    !! Work space for the function values at the quadrature points.
    !! Its size must be at least `nips` by `nipt`, the numbers of space
    !! and time quadrature points.
    REAL(DFP), INTENT(INOUT) :: temp(:)
    !! Work space for the coefficients of one projection.
    LOGICAL(LGT), INTENT(IN) :: onlyFaceBubble
    !! If true, the active rows start after the two vertex rows.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: icompo
    !! Not used.
  END SUBROUTINE obj_GetSTFacetDOFValueFromSTFunc
END INTERFACE

!----------------------------------------------------------------------------
!                                                    GetFacetDOFValue@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-09-05
! summary: Gets the space-time DOF values of the constant 1 on one edge
!
! Projects the constant function 1 onto the space-time basis of one edge
! of the quadrangle. The basis is the product of the edge basis in space
! and the basis of a time element.
!
! The result is a matrix `ans`. Row `i` belongs to the space function
! `i` of the edge. Column `j` belongs to the time function `j`. The
! entry `ans(i, j)` is the coefficient of their product.
!
! The routine finds the coefficients like
! [[QuadrangleH1FE_:GetSTFacetDOFValueFromSTFunc]], with the function 1.
!
! The routine always subtracts the vertex parts before it projects.
! `onlyFaceBubble` selects the active rows and leaves `ans` unchanged.
! If it is true, the active rows are `3:nns`. If it is false, they are
! `1:nns`. The active columns are `1:nnt` in both cases. Here `nns` is
! the number of space functions and `nnt` is the number of time
! functions.
!
! Changes:
!   - 2026-12-08: The vertex-vertex terms were subtracted twice
!     before the interior projection. Fixed, see
!     easifem/classes#716.
!   - 2026-12-17: The interior coefficients are now correct when
!     `onlyFaceBubble` is false.
!
! Examples
!
! - [test 1](|classes|QuadrangleH1LagrangeFE/examples/QuadrangleH1LagrangeFE_SpaceTimeFacet_test_1.F90)
!   active row and column ranges
! - [test 2](|classes|QuadrangleH1FE/examples/GetSTFacetDOFValueFromConstant_test_1.F90)
!   all coefficients are 1 for both values of `onlyFaceBubble`
!
! See also: [[QuadrangleH1FE_:GetSTFacetDOFValueFromSTFunc]],
! [[QuadrangleH1FE_:GetFacetDOFValueFromConstant]]

INTERFACE
  MODULE SUBROUTINE obj_GetSTFacetDOFValueFromConstant( &
    obj, elemsd, facetElemsd, timeElemsd, xij, times, localFaceNumber, &
    ans, nrowStart, nrowEnd, ncolStart, ncolEnd, massMat, ipiv, funcValue, &
    temp, onlyFaceBubble, icompo)
    CLASS(QuadrangleH1FE_), INTENT(INOUT) :: obj
    !! Finite element object.
    TYPE(ElemShapeData_), INTENT(INOUT) :: elemsd
    !! Shape data of the cell. Not used.
    TYPE(ElemShapeData_), INTENT(INOUT) :: facetElemsd
    !! Shape data of the edge at the edge quadrature points.
    !! Its `coord` holds the physical coordinates of the points.
    TYPE(ElemShapeData_), INTENT(INOUT) :: timeElemsd
    !! Shape data of the time element at its quadrature points.
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! Coordinates of the corners. Each column is one corner.
    REAL(DFP), INTENT(IN) :: times(:)
    !! Start and end time of the time element. The size is 2.
    INTEGER(I4B), INTENT(IN) :: localFaceNumber
    !! Local edge number, starting from 1.
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! Space-time DOF values. Rows are space functions, columns are time
    !! functions. Its size must be at least `nns` by `nnt`.
    INTEGER(I4B), INTENT(OUT) :: nrowStart
    !! First active row of `ans`.
    INTEGER(I4B), INTENT(OUT) :: nrowEnd
    !! Last active row of `ans`.
    INTEGER(I4B), INTENT(OUT) :: ncolStart
    !! First active column of `ans`.
    INTEGER(I4B), INTENT(OUT) :: ncolEnd
    !! Last active column of `ans`.
    REAL(DFP), INTENT(INOUT) :: massMat(:, :)
    !! Work space for the mass matrices of the projections.
    INTEGER(I4B), INTENT(INOUT) :: ipiv(:)
    !! Work space for the pivots of the linear solves.
    REAL(DFP), INTENT(INOUT) :: funcValue(:, :)
    !! Work space for the function values at the quadrature points.
    !! Its size must be at least `nips` by `nipt`, the numbers of space
    !! and time quadrature points.
    REAL(DFP), INTENT(INOUT) :: temp(:)
    !! Work space for the coefficients of one projection.
    LOGICAL(LGT), INTENT(IN) :: onlyFaceBubble
    !! If true, the active rows start after the two vertex rows.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: icompo
    !! Not used.
  END SUBROUTINE obj_GetSTFacetDOFValueFromConstant
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE QuadrangleH1FE_Class
