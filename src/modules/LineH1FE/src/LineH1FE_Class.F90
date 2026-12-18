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
! summary: LineH1FE public interfaces
!
! Defines the finite element type, its pointer wrapper and the procedures
! declared in this module. Implementations reside in the corresponding
! submodule.
!
MODULE LineH1FE_Class
USE AbstractFE_Class, ONLY: AbstractFE_
USE BaseType, ONLY: QuadraturePoint_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: LGT
IMPLICIT NONE
PRIVATE

PUBLIC :: LineH1FE_
PUBLIC :: LineH1FEPointer_

!----------------------------------------------------------------------------
!                                                           LineH1FE_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-29
! summary: Abstract H1 finite element on a line
!
! Base type of the H1 finite elements on a line.
! It extends [[AbstractFE_]] and adds no data components.
! It adds the quadrature, interpolation point and orientation bindings
! listed below.
!
! The type is abstract. Use [[LineH1LagrangeFE_]] or
! [[LineH1HierarchicalFE_]] instead.
!
! Examples
!
! - [test 1](|classes|LineH1LagrangeFE/examples/LineH1LagrangeFE_Quadrature_test_1.F90)
!   quadrature points
! - [test 1](|classes|LineH1LagrangeFE/examples/LineH1LagrangeFE_Interpolation_test_1.F90)
!   interpolation points
! - [test 1](|classes|LineH1LagrangeFE/examples/LineH1LagrangeFE_Orientation_test_1.F90)
!   orientation
!
! See also: [[LineH1LagrangeFE_]], [[LineH1HierarchicalFE_]]

TYPE, ABSTRACT, EXTENDS(AbstractFE_) :: LineH1FE_
CONTAINS
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: GetQuadraturePoints => &
    obj_GetQuadraturePoints
  !! Construct cell quadrature.
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: &
    GetFacetQuadraturePoints => obj_GetFacetQuadraturePoints
  !! Construct quadrature on one local facet.
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: SetQuadratureOrder => &
    obj_SetQuadratureOrder
  !! Set quadrature accuracy.
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: SetQuadratureType => &
    obj_SetQuadratureType
  !! Set quadrature rule types.
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: GetInterpolationPoints => &
    obj_GetInterpolationPoints
  !! Generate physical interpolation coordinates.
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: &
    GetTotalInterpolationPoints => obj_GetTotalInterpolationPoints
  !! Count interpolation points.
  PROCEDURE, PUBLIC, PASS(obj) :: SetOrientation => obj_SetOrientation
  !! Set topology-specific orientation data.
END TYPE LineH1FE_

!----------------------------------------------------------------------------
!                                                    LineH1FEPointer_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-29
! summary: Pointer wrapper for `LineH1FE_`
!
! Holds one pointer to a `LineH1FE_` object. Use it to build arrays of
! pointers, because Fortran has no array of pointers.
!
! The pointer `ptr` is null by default. The wrapper does not own its
! target. Keep another reference to the target if you must deallocate it.
!
TYPE :: LineH1FEPointer_
  CLASS(LineH1FE_), POINTER :: ptr => NULL()
  !! Pointer to the finite element; null by default.
END TYPE LineH1FEPointer_

!----------------------------------------------------------------------------
!                                                 GetQuadraturePoints@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-09-05
! summary: Construct cell quadrature
!
! Fills `quad` with the quadrature points and weights on the reference
! line. The rule comes from the quadrature options stored in `obj`.
! Set these options when you initiate the element, or later with
! `SetQuadratureOrder` and `SetQuadratureType`.
!
! Examples
!
! - [test 1](|classes|LineH1LagrangeFE/examples/LineH1LagrangeFE_Quadrature_test_1.F90)
! - [test 2](|classes|LineH1LagrangeFE/examples/LineH1LagrangeFE_Shapes_test_1.F90)
!
! See also: [[AbstractFE_]]

INTERFACE
  MODULE SUBROUTINE obj_GetQuadraturePoints(obj, quad)
    CLASS(LineH1FE_), INTENT(INOUT) :: obj
    !! Finite element object.
    TYPE(QuadraturePoint_), INTENT(INOUT) :: quad
    !! Quadrature points and weights on the reference line.
  END SUBROUTINE obj_GetQuadraturePoints
END INTERFACE

!----------------------------------------------------------------------------
!                                  GetFacetQuadraturePoints@QuadratureMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-09-05
! summary: Construct quadrature on one local facet
!
! Gets two matching quadrature rules for the local facet `localFaceNumber`.
! `quad` holds the points in the reference coordinates of the line.
! `facetQuad` holds the same points in the reference coordinates of the
! facet.
!
! @todo
! The line facet rule is not implemented yet. `quad` and `facetQuad`
! stay unchanged, and debug builds report an error.
! @endtodo
!
! Examples
!
! - [test 1](|classes|LineH1LagrangeFE/examples/LineH1LagrangeFE_Quadrature_test_1.F90)
!
! See also: [[AbstractFE_]]

INTERFACE
  MODULE SUBROUTINE obj_GetFacetQuadraturePoints(obj, quad, facetQuad, &
                                                 localFaceNumber)
    CLASS(LineH1FE_), INTENT(INOUT) :: obj
    !! Finite element object.
    TYPE(QuadraturePoint_), INTENT(INOUT) :: quad
    !! Facet quadrature points in the reference coordinates of the line.
    TYPE(QuadraturePoint_), INTENT(INOUT) :: facetQuad
    !! The same points in the reference coordinates of the facet.
    INTEGER(I4B), INTENT(IN) :: localFaceNumber
    !! Local facet number, starting from 1.
  END SUBROUTINE obj_GetFacetQuadraturePoints
END INTERFACE

!----------------------------------------------------------------------------
!                                                         SetOrder@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-17
! summary: Set quadrature accuracy
!
! Sets the order of the quadrature rule of the line element.
! A line has one direction, so only one value is used.
!
! The routine takes the first argument that is present, in this order:
!
! 1. `order(1)`
! 2. `order1`
! 3. `order2`
! 4. `order3`
!
! @note
! This changes the quadrature rule only. It does not change the
! polynomial order of the element.
! @endnote
!
! In debug builds, the routine raises an error if no argument is present.
!
! Examples
!
! - [test 1](|classes|LineH1LagrangeFE/examples/LineH1LagrangeFE_Quadrature_test_1.F90)
!
! See also: [[AbstractFE_]]

INTERFACE
  MODULE SUBROUTINE obj_SetQuadratureOrder(obj, order, order1, order2, order3)
    CLASS(LineH1FE_), INTENT(INOUT) :: obj
    !! Finite element object.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: order(:)
    !! Quadrature orders. Only `order(1)` is used.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: order1
    !! Quadrature order, used when `order` is absent.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: order2
    !! Quadrature order, used when `order` and `order1` are absent.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: order3
    !! Quadrature order, used when `order`, `order1` and `order2` are absent.
  END SUBROUTINE obj_SetQuadratureOrder
END INTERFACE

!----------------------------------------------------------------------------
!                                                   SetQuadratureType@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-17
! summary: Set quadrature rule types
!
! Sets the type of the quadrature rule of the line element.
! A line has one direction, so only one value is used.
!
! The routine takes the first argument that is present, in this order:
!
! 1. `quadratureType(1)`
! 2. `quadratureType1`
! 3. `quadratureType2`
! 4. `quadratureType3`
!
! In debug builds, the routine raises an error if no argument is present.
!
! Examples
!
! - [test 1](|classes|LineH1LagrangeFE/examples/LineH1LagrangeFE_Quadrature_test_1.F90)
!
! See also: [[AbstractFE_]]

INTERFACE
  MODULE SUBROUTINE obj_SetQuadratureType( &
    obj, quadratureType, quadratureType1, quadratureType2, quadratureType3)
    CLASS(LineH1FE_), INTENT(INOUT) :: obj
    !! Finite element object.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: quadratureType(:)
    !! Quadrature types. Only `quadratureType(1)` is used.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: quadratureType1
    !! Quadrature type, used when `quadratureType` is absent.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: quadratureType2
    !! Quadrature type, used when the two arguments above are absent.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: quadratureType3
    !! Quadrature type, used when the three arguments above are absent.
  END SUBROUTINE obj_SetQuadratureType
END INTERFACE

!----------------------------------------------------------------------------
!                                        GetTotalInterpolationPoints@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-09-05
! summary: Count interpolation points
!
! Returns the number of interpolation points of an H1 line element of
! order `order(1)`.
!
! The point type does not change the count, so `ipType` is not used.
!
! Returns:
!   ans : INTEGER(I4B) - number of interpolation points
!
! Examples
!
! - [test 1](|classes|LineH1LagrangeFE/examples/LineH1LagrangeFE_Interpolation_test_1.F90)
!
! See also: [[AbstractFE_]]

INTERFACE
  MODULE FUNCTION obj_GetTotalInterpolationPoints( &
    obj, order, ipType) RESULT(ans)
    CLASS(LineH1FE_), INTENT(INOUT) :: obj
    !! Finite element object.
    INTEGER(I4B), INTENT(IN) :: order(:)
    !! Polynomial order. Only `order(1)` is used.
    INTEGER(I4B), INTENT(IN) :: ipType(:)
    !! Interpolation point type. It is not used.
    INTEGER(I4B) :: ans
    !! Number of interpolation points.
  END FUNCTION obj_GetTotalInterpolationPoints
END INTERFACE

!----------------------------------------------------------------------------
!                                              GetInterpolationPoints@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-09-05
! summary: Generate physical interpolation coordinates
!
! Computes the interpolation points of the line in physical space.
! The points are placed between the end vertices given in `xij`.
!
! The routine uses `order(1)` and `ipType(1)`. It writes the points to
! `ans(1:nrow, 1:ncol)`. Each column is one point. Make `ans` large enough
! for all points.
!
! The optional `alpha`, `beta` and `lambda` use only their first entry.
! `alpha` and `beta` default to 0. `lambda` defaults to 0.5, which is the
! Legendre case.
!
! Changes:
!   - 2026-12-17: The default of `lambda` is 0.5, as for the quadrangle.
!     It was 0.
!
! Examples
!
! - [test 1](|classes|LineH1LagrangeFE/examples/LineH1LagrangeFE_Interpolation_test_1.F90)
! - [test 2](|classes|LineH1FE/examples/GetInterpolationPoints_test_1.F90)
!   default `lambda`
!
! See also: [[AbstractFE_]]

INTERFACE
  MODULE SUBROUTINE obj_GetInterpolationPoints( &
    obj, xij, ans, nrow, ncol, order, ipType, alpha, beta, lambda)
    CLASS(LineH1FE_), INTENT(INOUT) :: obj
    !! Finite element object.
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! Coordinates of the end vertices. Each column is one vertex.
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! Interpolation points. The active part is `ans(1:nrow, 1:ncol)`.
    INTEGER(I4B), INTENT(OUT) :: nrow
    !! Number of rows written to `ans`.
    INTEGER(I4B), INTENT(OUT) :: ncol
    !! Number of columns written to `ans`, that is the number of points.
    INTEGER(I4B), INTENT(IN) :: order(:)
    !! Polynomial order. Only `order(1)` is used.
    INTEGER(I4B), INTENT(IN) :: ipType(:)
    !! Interpolation point type. Only `ipType(1)` is used.
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha(:)
    !! Jacobi parameter. Only `alpha(1)` is used. Default is 0.
    REAL(DFP), OPTIONAL, INTENT(IN) :: beta(:)
    !! Jacobi parameter. Only `beta(1)` is used. Default is 0.
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda(:)
    !! Ultraspherical parameter. Only `lambda(1)` is used. Default is 0.5.
  END SUBROUTINE obj_GetInterpolationPoints
END INTERFACE

!----------------------------------------------------------------------------
!                                                   GetOrientation@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-07-12
! summary: Set topology-specific orientation data
!
! Sets the orientation of the cell of the line element.
!
! Only `cellOrient` and `tCell` are used. The face and edge arguments are
! accepted but ignored.
!
! Examples
!
! - [test 1](|classes|LineH1LagrangeFE/examples/LineH1LagrangeFE_Orientation_test_1.F90)
!
! See also: [[AbstractFE_]]

INTERFACE
  MODULE SUBROUTINE obj_SetOrientation( &
    obj, cellOrient, faceOrient, edgeOrient, tCell, tFace, tEdge, errCheck)
    CLASS(LineH1FE_), INTENT(INOUT) :: obj
    !! Finite element object.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: cellOrient(:)
    !! Cell orientation.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: faceOrient(:, :)
    !! Face orientation. It is ignored.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: edgeOrient(:)
    !! Edge orientation. It is ignored.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: tCell
    !! Number of entries of `cellOrient` to use.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: tFace
    !! Number of face columns. It is ignored.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: tEdge
    !! Number of edge entries. It is ignored.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: errCheck
    !! Error-check flag. It is passed on to the cell orientation setter.
  END SUBROUTINE obj_SetOrientation
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE LineH1FE_Class
