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
! summary: TriangleH1FE public interfaces
!
! Defines the finite element type, its pointer wrapper and the procedures
! declared in this module. Implementations reside in the corresponding H1FE
! submodule.
!
MODULE TriangleH1FE_Class
USE AbstractFE_Class, ONLY: AbstractFE_
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: QuadraturePoint_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE UserFunction_Class, ONLY: UserFunction_
IMPLICIT NONE
PRIVATE

PUBLIC :: TriangleH1FE_
PUBLIC :: TriangleH1FEPointer_

!----------------------------------------------------------------------------
!                                                           TriangleH1FE_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-29
! summary: Base class of the H1 finite elements on a triangle
!
! `TriangleH1FE_` extends `AbstractFE_` and adds no data components.
! It supplies the parts that depend on the triangle shape only:
! quadrature points, interpolation points, edge orientation and the
! values of degrees of freedom on edges.
!
! @note
! The type is a base class. Use a concrete type, such as
! `TriangleH1LagrangeFE_` or `TriangleH1HierarchicalFE_`, to evaluate
! shape functions.
! @endnote
!
! Examples
!
! - [test 1](|classes|H1FE/examples/Triangle/TriangleH1LagrangeFE_Quadrature_test_1.F90)
! - [test 2](|classes|H1FE/examples/Triangle/FixOrientOfNptrs_test_1.F90)
! - [test 3](|classes|H1FE/examples/Triangle/GetInterpolationPoints_test_1.F90)
!
! See also: [[AbstractFE_]]
TYPE, EXTENDS(AbstractFE_) :: TriangleH1FE_
CONTAINS
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: GetQuadraturePoints => &
    obj_GetQuadraturePoints
  !! Builds the quadrature points of the triangle.
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: &
    GetFacetQuadraturePoints => obj_GetFacetQuadraturePoints
  !! Builds the quadrature points on one edge.
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: SetQuadratureOrder => &
    obj_SetQuadratureOrder
  !! Sets the order of the quadrature rule.
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: SetQuadratureType => &
    obj_SetQuadratureType
  !! Sets the type of the quadrature rule.
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: &
    GetTotalInterpolationPoints => obj_GetTotalInterpolationPoints
  !! Returns the number of interpolation points.
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: GetInterpolationPoints => &
    obj_GetInterpolationPoints
  !! Computes the interpolation points in physical space.
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: &
    GetFacetDOFValueFromConstant => obj_GetFacetDOFValueFromConstant
  !! Project the unit constant on a spatial facet.
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: &
    GetFacetDOFValueFromSTFunc => obj_GetFacetDOFValueFromSTFunc
  !! Project a user function on a spatial facet.
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: &
    GetSTFacetDOFValueFromSTFunc => obj_GetSTFacetDOFValueFromSTFunc
  !! Project coefficients on a space-time facet.
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: &
    GetSTFacetDOFValueFromConstant => obj_GetSTFacetDOFValueFromConstant
  !! Project coefficients on a space-time facet.
  PROCEDURE, PUBLIC, PASS(obj) :: FixOrientOfNptrs => &
    obj_FixOrientOfNptrs
  !! Reorders the node numbers according to the edge orientations.
  PROCEDURE, PUBLIC, PASS(obj) :: SetOrientation => &
    obj_SetOrientation
  !! Stores the orientation of the cell, faces and edges.
END TYPE TriangleH1FE_

!----------------------------------------------------------------------------
!                                                    TriangleH1FEPointer_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-29
! summary: Pointer wrapper of `TriangleH1FE_`
!
! Holds one pointer to a `TriangleH1FE_` object. Fortran cannot make
! an array of pointers, so use an array of this type instead.
!
! The pointer `ptr` is null at the start. The wrapper does not own its
! target. You must free the target yourself.
!
TYPE :: TriangleH1FEPointer_
  CLASS(TriangleH1FE_), POINTER :: ptr => NULL()
  !! Pointer to the finite element, null at the start.
END TYPE TriangleH1FEPointer_

!----------------------------------------------------------------------------
!                                             TriangleH1FEPointer@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-07-12
! summary: Construct cell quadrature
!
! Builds the quadrature points of the reference triangle.
!
! The quadrature order and type set in the element define the rule.
! Use `SetQuadratureOrder` and `SetQuadratureType` to change them.
!
! Examples
!
! - [test 1](|classes|H1FE/examples/Triangle/TriangleH1LagrangeFE_Quadrature_test_1.F90)
! - [test 2](|classes|H1FE/examples/Triangle/TriangleH1LagrangeFE_Shapes_test_1.F90)
! - [test 3](|classes|H1FE/examples/Triangle/TriangleH1HierarchicalFE_Shapes_test_1.F90)
!
! See also: [[TriangleH1FE_:GetFacetQuadraturePoints]]

INTERFACE
  MODULE SUBROUTINE obj_GetQuadraturePoints(obj, quad)
    CLASS(TriangleH1FE_), INTENT(INOUT) :: obj
    !! Finite element object.
    TYPE(QuadraturePoint_), INTENT(INOUT) :: quad
    !! Quadrature points of the reference triangle.
  END SUBROUTINE obj_GetQuadraturePoints
END INTERFACE

!----------------------------------------------------------------------------
!                                           GetFacetQuadraturePoints@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-09-05
! summary: Construct quadrature on one local facet
!
! Builds the quadrature points on one edge of the reference triangle.
! In 2D an edge is a facet.
!
! The routine returns two sets of points for the same rule.
!
! 1. `quad` holds the points in the coordinates of the triangle.
! 2. `facetQuad` holds the points in the coordinates of the edge.
!
! The quadrature order and type set in the element define the rule.
!
! Examples
!
! - [test 1](|classes|H1FE/examples/Triangle/TriangleH1LagrangeFE_Quadrature_test_1.F90)
! - [test 2](|classes|H1FE/examples/Triangle/TriangleH1LagrangeFE_Shapes_test_1.F90)
! - [test 3](|classes|H1FE/examples/Triangle/TriangleH1HierarchicalFE_Shapes_test_1.F90)
!
! See also: [[TriangleH1FE_:GetQuadraturePoints]]

INTERFACE
  MODULE SUBROUTINE obj_GetFacetQuadraturePoints(obj, quad, facetQuad, &
                                                 localFaceNumber)
    CLASS(TriangleH1FE_), INTENT(INOUT) :: obj
    !! Finite element object.
    TYPE(QuadraturePoint_), INTENT(INOUT) :: quad
    !! Quadrature points of the edge in the coordinates of the triangle.
    TYPE(QuadraturePoint_), INTENT(INOUT) :: facetQuad
    !! Quadrature points of the edge in the coordinates of the edge.
    INTEGER(I4B), INTENT(IN) :: localFaceNumber
    !! Local number of the edge, starting from 1.
  END SUBROUTINE obj_GetFacetQuadraturePoints
END INTERFACE

!----------------------------------------------------------------------------
!                                                           SetOrder@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-17
! summary: Set quadrature accuracy
!
! Sets the order of the quadrature rule of the element. The rule then
! integrates polynomials of this order exactly. The order of the finite
! element itself does not change.
!
! A triangle uses one quadrature order. The routine picks the value in
! this order:
!
! 1. the first entry of `order`;
! 2. `order1`;
! 3. `order2`;
! 4. `order3`.
!
! @note
! Pass at least one of these arguments. In debug builds, the routine
! raises an error when you pass none.
! @endnote
!
! Examples
!
! - [test 1](|classes|H1FE/examples/Triangle/TriangleH1LagrangeFE_Quadrature_test_1.F90)
! - [test 2](|classes|H1FE/examples/Triangle/GetFacetDOFValueFromSTFunc_test_1.F90)
!
! See also: [[TriangleH1FE_:SetQuadratureType]]

INTERFACE
  MODULE SUBROUTINE obj_SetQuadratureOrder(obj, order, order1, order2, order3)
    CLASS(TriangleH1FE_), INTENT(INOUT) :: obj
    !! Finite element object.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: order(:)
    !! Quadrature order, only `order(1)` is used.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: order1
    !! Quadrature order, used when `order` is absent.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: order2
    !! Quadrature order, used when the two arguments above are absent.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: order3
    !! Quadrature order, used when the three arguments above are absent.
  END SUBROUTINE obj_SetQuadratureOrder
END INTERFACE

!----------------------------------------------------------------------------
!                                                   SetQuadratureType@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-17
! summary: Set quadrature rule types
!
! Sets the type of the quadrature rule of the element.
!
! A triangle uses one rule type. The routine picks the value in this
! order:
!
! 1. the first entry of `quadratureType`;
! 2. `quadratureType1`;
! 3. `quadratureType2`;
! 4. `quadratureType3`.
!
! @note
! Pass at least one of these arguments. In debug builds, the routine
! raises an error when you pass none.
! @endnote
!
! Examples
!
! - [test 1](|classes|H1FE/examples/Triangle/TriangleH1LagrangeFE_Quadrature_test_1.F90)
!
! See also: [[TriangleH1FE_:SetQuadratureOrder]]

INTERFACE
  MODULE SUBROUTINE obj_SetQuadratureType( &
    obj, quadratureType, quadratureType1, quadratureType2, quadratureType3)
    CLASS(TriangleH1FE_), INTENT(INOUT) :: obj
    !! Finite element object.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: quadratureType(:)
    !! Quadrature type, only `quadratureType(1)` is used.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: quadratureType1
    !! Quadrature type, used when `quadratureType` is absent.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: quadratureType2
    !! Quadrature type, used when the two arguments above are absent.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: quadratureType3
    !! Quadrature type, used when the three arguments above are absent.
  END SUBROUTINE obj_SetQuadratureType
END INTERFACE

!----------------------------------------------------------------------------
!                                       GetTotalInterpolationPoints@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-09-05
! summary: Count interpolation points
!
! Returns the number of interpolation points of a triangle.
!
! The routine uses only the first entry of `order` and `ipType`.
! If `ipType(1)` is the center type, the answer is one.
! Otherwise the answer is the number of H1 nodes of a triangle of
! order `order(1)`. For example, order 2 gives 6 and order 3 gives 10.
!
! Returns:
!   ans : INTEGER(I4B) - number of interpolation points
!
! Examples
!
! - [test 1](|classes|H1FE/examples/Triangle/GetInterpolationPoints_test_1.F90)
! - [test 2](|classes|H1FE/examples/Triangle/TriangleH1LagrangeFE_Interpolation_test_1.F90)
!
! See also: [[TriangleH1FE_:GetInterpolationPoints]]

INTERFACE
  MODULE FUNCTION obj_GetTotalInterpolationPoints( &
    obj, order, ipType) RESULT(ans)
    CLASS(TriangleH1FE_), INTENT(INOUT) :: obj
    !! Finite element object.
    INTEGER(I4B), INTENT(IN) :: order(:)
    !! Polynomial order, only `order(1)` is used.
    INTEGER(I4B), INTENT(IN) :: ipType(:)
    !! Interpolation point type, only `ipType(1)` is used.
    !! Use the constants of `TypeInterpolationOpt`.
    INTEGER(I4B) :: ans
    !! Number of interpolation points.
  END FUNCTION obj_GetTotalInterpolationPoints
END INTERFACE

!----------------------------------------------------------------------------
!                                             GetInterpolationPoints@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-09-05
! summary: Generate physical interpolation coordinates
!
! Computes the interpolation points of a triangle in physical space.
! The points depend on the vertices `xij`, the `order` and the point
! type `ipType`.
!
! The routine uses only the first entry of `order`, `ipType`, `alpha`,
! `beta` and `lambda`.
!
! If `order(1)` is zero, the routine returns one point. This point is
! the centroid, the mean of the vertices. A constant basis, such as the
! one used by DG elements, needs it.
!
! Otherwise the points are stored in the first `nrow` rows and the
! first `ncol` columns of `ans`. Each column is one point.
!
! `alpha` and `beta` default to 0. `lambda` defaults to 0.5, which is the
! Legendre case.
!
! @note
! `ans` must be large enough. Use `GetTotalInterpolationPoints` to get
! the number of columns.
! @endnote
!
! Changes:
!   - 2026-10-30: Return the centroid for a constant element.
!   - 2026-12-17: The default of `lambda` is 0.5, as for the quadrangle.
!     It was 0.
!
! Examples
!
! - [test 1](|classes|H1FE/examples/Triangle/GetInterpolationPoints_test_1.F90)
! - [test 2](|classes|H1FE/examples/Triangle/TriangleH1LagrangeFE_Interpolation_test_1.F90)
! - [test 3](|classes|H1FE/examples/Triangle/GetInterpolationPoints_test_2.F90)
!   default `lambda`
!
! See also: [[TriangleH1FE_:GetTotalInterpolationPoints]]

INTERFACE
  MODULE SUBROUTINE obj_GetInterpolationPoints( &
    obj, xij, ans, nrow, ncol, order, ipType, alpha, beta, lambda)
    CLASS(TriangleH1FE_), INTENT(INOUT) :: obj
    !! Finite element object.
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! Coordinates of the vertices, one column per vertex.
    !! The number of rows is the spatial dimension.
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! Coordinates of the points, one column per point.
    !! Only `ans(1:nrow, 1:ncol)` is set.
    INTEGER(I4B), INTENT(OUT) :: nrow
    !! Number of rows written to `ans`.
    INTEGER(I4B), INTENT(OUT) :: ncol
    !! Number of columns written to `ans`.
    INTEGER(I4B), INTENT(IN) :: order(:)
    !! Polynomial order, only `order(1)` is used.
    INTEGER(I4B), INTENT(IN) :: ipType(:)
    !! Interpolation point type, only `ipType(1)` is used.
    !! Use the constants of `TypeInterpolationOpt`.
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha(:)
    !! Jacobi parameter alpha, only `alpha(1)` is used.
    REAL(DFP), OPTIONAL, INTENT(IN) :: beta(:)
    !! Jacobi parameter beta, only `beta(1)` is used.
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda(:)
    !! Ultraspherical parameter, only `lambda(1)` is used.
  END SUBROUTINE obj_GetInterpolationPoints
END INTERFACE

!----------------------------------------------------------------------------
!                                                    FixOrientOfNptrs@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-29
! summary: Reorder connectivity according to facet orientations
!
! Reorders the node numbers in `nptrs` so that they follow the edge
! orientations stored in the element.
!
! When the order is greater than two, each edge holds interior nodes.
! The routine reverses the interior nodes of an edge when the
! orientation of that edge is negative.
!
! The vertex entries and the cell interior entries stay unchanged.
!
! @note
! Call `SetOrientation` first to store the orientations.
! @endnote
!
! Examples
!
! - [test 1](|classes|H1FE/examples/Triangle/FixOrientOfNptrs_test_1.F90)
! - [test 2](|classes|H1FE/examples/Triangle/TriangleH1LagrangeFE_Orientation_test_1.F90)
!
! See also: [[TriangleH1FE_:SetOrientation]]

INTERFACE
  MODULE SUBROUTINE obj_FixOrientOfNptrs(obj, nptrs, tsize)
    CLASS(TriangleH1FE_), INTENT(INOUT) :: obj
    !! Finite element object.
    INTEGER(I4B), INTENT(INOUT) :: nptrs(:)
    !! Node numbers of the element, reordered on return.
    !! Only the first `tsize` entries are used.
    INTEGER(I4B), INTENT(IN) :: tsize
    !! Number of active entries in `nptrs`.
  END SUBROUTINE obj_FixOrientOfNptrs
END INTERFACE

!----------------------------------------------------------------------------
!                                                    GetFacetDOFValue@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-09-05
! summary: Project the constant function one on a facet of the triangle
!
! Computes the DOF coefficients of the constant function one on one
! facet of the triangle, by an L2 projection.
!
! If `onlyFaceBubble` is true, the routine first subtracts the linear
! interpolant of the two end points. It then returns only the interior
! coefficients, so the end points get no coefficient.
!
! If `onlyFaceBubble` is false, `ans` holds the coefficients of all
! facet basis functions.
!
! The routine does not use `icompo`.
!
! Examples
!
! - [test 1](|classes|H1FE/examples/Triangle/TriangleH1LagrangeFE_FacetConstant_test_1.F90)
!
! See also: [[AbstractFE_]]

INTERFACE
  MODULE SUBROUTINE obj_GetFacetDOFValueFromConstant( &
    obj, elemsd, facetElemsd, xij, localFaceNumber, ans, tsize, &
    massMat, ipiv, funcValue, onlyFaceBubble, icompo)
    CLASS(TriangleH1FE_), INTENT(INOUT) :: obj
    !! Finite element object of the declared class.
    TYPE(ElemShapeData_), INTENT(INOUT) :: elemsd
    !! Cell shape data, or cell traces at a facet quadrature rule.
    TYPE(ElemShapeData_), INTENT(INOUT) :: facetElemsd
    !! Facet shape data at the corresponding facet quadrature points.
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! Physical geometry-node coordinates; coordinate directions are rows.
    INTEGER(I4B), INTENT(IN) :: localFaceNumber
    !! One-based local face number.
    REAL(DFP), INTENT(INOUT) :: ans(:)
    !! DOF coefficient buffer; active entries or ranges are returned
    !! separately.
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! Number of coefficients written to ans.
    REAL(DFP), INTENT(INOUT) :: massMat(:, :)
    !! Caller-owned mass-matrix workspace for projection-based overloads.
    INTEGER(I4B), INTENT(INOUT) :: ipiv(:)
    !! Pivot workspace for projection-based overloads.
    LOGICAL(LGT), INTENT(IN) :: onlyFaceBubble
    !! If true, return only interior spatial DOFs; see method description.
    REAL(DFP), INTENT(INOUT) :: funcValue(:)
    !! Caller-owned sample workspace; size must fit the active quadrature.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: icompo
    !! Optional vector component index where supported; scalar paths ignore
    !! it.
  END SUBROUTINE obj_GetFacetDOFValueFromConstant
END INTERFACE

!----------------------------------------------------------------------------
!                                   GetFacetDOFValueFromUserFunction@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-09-05
! summary: Reserved interface, not implemented
!
! This interface has no implementation and no type-bound binding.
! Do not call it.
!
! To project a user function on a facet, call the `GetFacetDOFValue`
! generic with the argument `times`. It selects
! `obj_GetFacetDOFValueFromSTFunc`.
!
! See also: [[AbstractFE_:GetFacetDOFValue]]

INTERFACE
  MODULE SUBROUTINE obj_GetFacetDOFValueFromUserFunction( &
    obj, elemsd, facetElemsd, xij, localFaceNumber, func, ans, tsize, &
    massMat, ipiv, funcValue, onlyFaceBubble)
    CLASS(TriangleH1FE_), INTENT(INOUT) :: obj
    !! Finite element object of the declared class.
    TYPE(ElemShapeData_), INTENT(INOUT) :: elemsd
    !! Cell shape data, or cell traces at a facet quadrature rule.
    TYPE(ElemShapeData_), INTENT(INOUT) :: facetElemsd
    !! Facet shape data at the corresponding facet quadrature points.
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! Physical geometry-node coordinates; coordinate directions are rows.
    INTEGER(I4B), INTENT(IN) :: localFaceNumber
    !! One-based local face number.
    TYPE(UserFunction_), INTENT(INOUT) :: func
    !! Scalar or vector user function as supported by this overload.
    REAL(DFP), INTENT(INOUT) :: ans(:)
    !! DOF coefficient buffer; active entries or ranges are returned
    !! separately.
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! Number of coefficients written to ans.
    REAL(DFP), INTENT(INOUT) :: massMat(:, :)
    !! Caller-owned mass-matrix workspace for projection-based overloads.
    INTEGER(I4B), INTENT(INOUT) :: ipiv(:)
    !! Pivot workspace for projection-based overloads.
    REAL(DFP), INTENT(INOUT) :: funcValue(:)
    !! Caller-owned sample workspace; size must fit the active quadrature.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: onlyFaceBubble
    !! If true, return only interior spatial DOFs; see method description.
  END SUBROUTINE obj_GetFacetDOFValueFromUserFunction
END INTERFACE

!----------------------------------------------------------------------------
!                                                    GetFacetDOFValue@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-09-05
! summary: Project a space-time function on a space-time facet
!
! Computes the DOF coefficients of a scalar user function `func` on a
! space-time facet. The facet is one triangle face times the time
! interval `times`. The function takes four arguments: x, y, z and t.
!
! The coefficients go into the matrix `ans`. Rows belong to the spatial
! facet basis and columns to the time basis. The routine fills, in order:
!
! 1. the four vertex values of the function,
! 2. the spatial interior coefficients at both end times,
! 3. the time interior coefficients at both end points of the facet,
! 4. the interior coefficients of the products of the two bases.
!
! If `onlyFaceBubble` is false, the active block is the whole matrix.
! If `onlyFaceBubble` is true, the active rows start after the two
! spatial vertices. All time columns stay active.
! The routine returns the active block in `nrowStart:nrowEnd` and
! `ncolStart:ncolEnd`.
!
! The routine does not use `icompo`.
!
! The routine reproduces any function of the discrete space.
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
! - [test 1](|classes|H1FE/examples/Triangle/TriangleH1LagrangeFE_SpaceTimeFacet_test_1.F90)
!   active row and column ranges
! - [test 2](|classes|H1FE/examples/Triangle/TriangleH1LagrangeFE_SpaceTimeFacet_test_2.F90)
!   a function in the discrete space is reproduced
! - [test 3](|classes|H1FE/examples/Triangle/GetSTFacetDOFValueFromSTFunc_test_1.F90)
!   `onlyFaceBubble` is false; all rows and columns are active
!
! See also: [[AbstractFE_]]

INTERFACE
  MODULE SUBROUTINE obj_GetSTFacetDOFValueFromSTFunc( &
    obj, elemsd, facetElemsd, timeElemsd, xij, times, localFaceNumber, &
    func, ans, nrowStart, nrowEnd, ncolStart, ncolEnd, massMat, ipiv, &
    funcValue, temp, onlyFaceBubble, icompo)
    CLASS(TriangleH1FE_), INTENT(INOUT) :: obj
    !! Finite element object of the declared class.
    TYPE(ElemShapeData_), INTENT(INOUT) :: elemsd
    !! Cell shape data, or cell traces at a facet quadrature rule.
    TYPE(ElemShapeData_), INTENT(INOUT) :: facetElemsd
    !! Facet shape data at the corresponding facet quadrature points.
    TYPE(ElemShapeData_), INTENT(INOUT) :: timeElemsd
    !! Prepared time-element shape data.
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! Physical geometry-node coordinates; coordinate directions are rows.
    REAL(DFP), INTENT(IN) :: times(:)
    !! Time interval endpoints; SIZE(times) = 2.
    INTEGER(I4B), INTENT(IN) :: localFaceNumber
    !! One-based local face number.
    TYPE(UserFunction_), INTENT(INOUT) :: func
    !! Scalar or vector user function as supported by this overload.
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! DOF coefficient buffer; active entries or ranges are returned
    !! separately.
    INTEGER(I4B), INTENT(OUT) :: nrowStart
    !! First active spatial coefficient row in ans.
    INTEGER(I4B), INTENT(OUT) :: nrowEnd
    !! Last active spatial coefficient row in ans.
    INTEGER(I4B), INTENT(OUT) :: ncolStart
    !! First active time coefficient column in ans.
    INTEGER(I4B), INTENT(OUT) :: ncolEnd
    !! Last active time coefficient column in ans.
    REAL(DFP), INTENT(INOUT) :: massMat(:, :)
    !! Caller-owned mass-matrix workspace for projection-based overloads.
    INTEGER(I4B), INTENT(INOUT) :: ipiv(:)
    !! Pivot workspace for projection-based overloads.
    REAL(DFP), INTENT(INOUT) :: funcValue(:, :)
    !! Caller-owned sample workspace; size must fit the active quadrature.
    REAL(DFP), INTENT(INOUT) :: temp(:)
    !! Coefficient workspace; SIZE(temp) must fit the projected DOF block.
    LOGICAL(LGT), INTENT(IN) :: onlyFaceBubble
    !! If true, return only interior spatial DOFs; see method description.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: icompo
    !! Optional vector component index where supported; scalar paths ignore
    !! it.
  END SUBROUTINE obj_GetSTFacetDOFValueFromSTFunc
END INTERFACE

!----------------------------------------------------------------------------
!                                                    GetFacetDOFValue@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-09-05
! summary: Project the constant function one on a space-time facet
!
! Computes the DOF coefficients of the constant function one on a
! space-time facet. The facet is one triangle face times the time
! interval `times`.
!
! The coefficients go into the matrix `ans`. Rows belong to the spatial
! facet basis and columns to the time basis. The routine fills, in order:
!
! 1. the four vertex values, all equal to one,
! 2. the spatial interior coefficients at both end times,
! 3. the time interior coefficients at both end points of the facet,
! 4. the interior coefficients of the products of the two bases.
!
! If `onlyFaceBubble` is false, the active block is the whole matrix.
! If `onlyFaceBubble` is true, the active rows start after the two
! spatial vertices. All time columns stay active.
! The routine returns the active block in `nrowStart:nrowEnd` and
! `ncolStart:ncolEnd`.
!
! The routine does not use `icompo`.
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
! - [test 1](|classes|H1FE/examples/Triangle/TriangleH1LagrangeFE_SpaceTimeFacet_test_1.F90)
!   active row and column ranges
! - [test 2](|classes|H1FE/examples/Triangle/GetSTFacetDOFValueFromConstant_test_1.F90)
!   all coefficients are 1 for both values of `onlyFaceBubble`
!
! See also: [[AbstractFE_]]

INTERFACE
  MODULE SUBROUTINE obj_GetSTFacetDOFValueFromConstant( &
    obj, elemsd, facetElemsd, timeElemsd, xij, times, localFaceNumber, &
    ans, nrowStart, nrowEnd, ncolStart, ncolEnd, massMat, ipiv, funcValue, &
    temp, onlyFaceBubble, icompo)
    CLASS(TriangleH1FE_), INTENT(INOUT) :: obj
    !! Finite element object of the declared class.
    TYPE(ElemShapeData_), INTENT(INOUT) :: elemsd
    !! Cell shape data, or cell traces at a facet quadrature rule.
    TYPE(ElemShapeData_), INTENT(INOUT) :: facetElemsd
    !! Facet shape data at the corresponding facet quadrature points.
    TYPE(ElemShapeData_), INTENT(INOUT) :: timeElemsd
    !! Prepared time-element shape data.
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! Physical geometry-node coordinates; coordinate directions are rows.
    REAL(DFP), INTENT(IN) :: times(:)
    !! Time interval endpoints; SIZE(times) = 2.
    INTEGER(I4B), INTENT(IN) :: localFaceNumber
    !! One-based local face number.
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! DOF coefficient buffer; active entries or ranges are returned
    !! separately.
    INTEGER(I4B), INTENT(OUT) :: nrowStart
    !! First active spatial coefficient row in ans.
    INTEGER(I4B), INTENT(OUT) :: nrowEnd
    !! Last active spatial coefficient row in ans.
    INTEGER(I4B), INTENT(OUT) :: ncolStart
    !! First active time coefficient column in ans.
    INTEGER(I4B), INTENT(OUT) :: ncolEnd
    !! Last active time coefficient column in ans.
    REAL(DFP), INTENT(INOUT) :: massMat(:, :)
    !! Caller-owned mass-matrix workspace for projection-based overloads.
    INTEGER(I4B), INTENT(INOUT) :: ipiv(:)
    !! Pivot workspace for projection-based overloads.
    REAL(DFP), INTENT(INOUT) :: funcValue(:, :)
    !! Caller-owned sample workspace; size must fit the active quadrature.
    REAL(DFP), INTENT(INOUT) :: temp(:)
    !! Coefficient workspace; SIZE(temp) must fit the projected DOF block.
    LOGICAL(LGT), INTENT(IN) :: onlyFaceBubble
    !! If true, return only interior spatial DOFs; see method description.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: icompo
    !! Optional vector component index where supported; scalar paths ignore
    !! it.
  END SUBROUTINE obj_GetSTFacetDOFValueFromConstant
END INTERFACE

!----------------------------------------------------------------------------
!                                                     GetOrientation@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-07-12
! summary: Set topology-specific orientation data
!
! Stores the orientation of the cell, the faces and the edges of the
! element in its basis options.
!
! Each part is optional. The routine stores only the parts you pass.
! `FixOrientOfNptrs` later uses these values.
!
! The check requested by `errCheck` applies to the cell and face data.
! The edge data are never checked.
!
! Examples
!
! - [test 1](|classes|H1FE/examples/Triangle/FixOrientOfNptrs_test_1.F90)
! - [test 2](|classes|H1FE/examples/Triangle/TriangleH1LagrangeFE_Orientation_test_1.F90)
!
! See also: [[TriangleH1FE_:FixOrientOfNptrs]]

INTERFACE
  MODULE SUBROUTINE obj_SetOrientation( &
    obj, cellOrient, faceOrient, edgeOrient, tCell, tFace, tEdge, errCheck)
    CLASS(TriangleH1FE_), INTENT(INOUT) :: obj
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
    !! If true, the input of the cell and face data is checked.
    !! The check is active in debug builds only.
  END SUBROUTINE obj_SetOrientation
END INTERFACE

!----------------------------------------------------------------------------
!                                                   GetFacetDOFValue@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-09-05
! summary: Project a user function on a spatial facet
!
! Computes the DOF coefficients of a user function `func` on one facet
! of the triangle, by an L2 projection. The routine evaluates the
! function at the time `times`.
!
! The function can return a scalar or a vector. For a vector, the
! routine uses the component `icompo`. The default is 1. A vector
! function can have any number of components.
!
! The routine calls the function with the arguments `(x, y, z, t)`. It
! sets the coordinates that the element does not use to zero.
!
! If `onlyFaceBubble` is true, the routine first subtracts the linear
! interpolant of the two end points. It then returns only the interior
! coefficients, so the end points get no coefficient.
!
! If `onlyFaceBubble` is false, `ans` holds the coefficients of all
! facet basis functions.
!
! Changes:
!   - 2026-12-17: The vertex values now use the time `times`. The unused
!     z coordinate is zero.
!   - 2026-12-17: A vector function can have more than 10 components.
!
! Examples
!
! - [test 1](|classes|H1FE/examples/Triangle/GetFacetDOFValueFromSTFunc_test_1.F90)
!   function at a nonzero time
! - [test 2](|classes|H1FE/examples/Triangle/GetFacetDOFValueFromSTFunc_test_2.F90)
!   vector function with 12 components
! - [test 3](|classes|H1FE/examples/Triangle/TriangleH1LagrangeFE_FacetFunction_test_1.F90)
!   constant function on a cubic facet
!
! See also: [[AbstractFE_]]

INTERFACE
  MODULE SUBROUTINE obj_GetFacetDOFValueFromSTFunc( &
    obj, elemsd, facetElemsd, xij, times, localFaceNumber, func, ans, tsize, &
    massMat, ipiv, funcValue, onlyFaceBubble, icompo)
    CLASS(TriangleH1FE_), INTENT(INOUT) :: obj
    !! Finite element object of the declared class.
    TYPE(ElemShapeData_), INTENT(INOUT) :: elemsd
    !! Cell shape data, or cell traces at a facet quadrature rule.
    TYPE(ElemShapeData_), INTENT(INOUT) :: facetElemsd
    !! Facet shape data at the corresponding facet quadrature points.
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! Physical geometry-node coordinates; coordinate directions are rows.
    REAL(DFP), INTENT(IN) :: times
    !! Physical evaluation time.
    INTEGER(I4B), INTENT(IN) :: localFaceNumber
    !! One-based local face number.
    TYPE(UserFunction_), INTENT(INOUT) :: func
    !! Scalar or vector user function as supported by this overload.
    REAL(DFP), INTENT(INOUT) :: ans(:)
    !! DOF coefficient buffer; active entries or ranges are returned
    !! separately.
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! Number of coefficients written to ans.
    REAL(DFP), INTENT(INOUT) :: massMat(:, :)
    !! Caller-owned mass-matrix workspace for projection-based overloads.
    INTEGER(I4B), INTENT(INOUT) :: ipiv(:)
    !! Pivot workspace for projection-based overloads.
    REAL(DFP), INTENT(INOUT) :: funcValue(:)
    !! Caller-owned sample workspace; size must fit the active quadrature.
    LOGICAL(LGT), INTENT(IN) :: onlyFaceBubble
    !! If true, return only interior spatial DOFs; see method description.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: icompo
    !! Optional vector component index where supported; scalar paths ignore
    !! it.
  END SUBROUTINE obj_GetFacetDOFValueFromSTFunc
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE TriangleH1FE_Class
