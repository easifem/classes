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
! summary: PrismH1FE public interfaces
!
! Defines the finite element type, its pointer wrapper and the procedures
! declared in this module. Implementations reside in the corresponding H1FE
! submodule.
!
MODULE PrismH1FE_Class
USE AbstractFE_Class, ONLY: AbstractFE_
USE BaseType, ONLY: QuadraturePoint_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: LGT

IMPLICIT NONE

PRIVATE

PUBLIC :: PrismH1FE_
PUBLIC :: PrismH1FEPointer_

CHARACTER(*), PARAMETER :: modName = "PrismH1FE_Class"

!----------------------------------------------------------------------------
!                                                           PrismH1FE_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-29
! summary: Abstract base type of the H1 finite elements on a prism
!
! `PrismH1FE_` extends `AbstractFE_`. It adds no data components. It
! declares the quadrature and interpolation-point bindings of a prism.
!
! The type is abstract. Use a concrete extension such as
! `PrismH1LagrangeFE_`.
!
! @note
! All the bindings declared here are placeholders. They do nothing, and
! in DEBUG mode they raise an under-development error.
! @endnote
!
TYPE, ABSTRACT, EXTENDS(AbstractFE_) :: PrismH1FE_
CONTAINS
  PROCEDURE, PUBLIC, PASS(obj) :: GetQuadraturePoints => &
    obj_GetQuadraturePoints
  !! Get Quadrature Points (WIP).
  PROCEDURE, PUBLIC, PASS(obj) :: &
    GetFacetQuadraturePoints => obj_GetFacetQuadraturePoints
  !! Get Facet Quadrature Points (WIP).
  PROCEDURE, PUBLIC, PASS(obj) :: SetQuadratureOrder => &
    obj_SetQuadratureOrder
  !! Set Quadrature Order (WIP).
  PROCEDURE, PUBLIC, PASS(obj) :: SetQuadratureType => &
    obj_SetQuadratureType
  !! Set Quadrature Type (WIP).
  PROCEDURE, PUBLIC, PASS(obj) :: GetInterpolationPoints => &
    obj_GetInterpolationPoints
  !! Get Interpolation Points (WIP).
  PROCEDURE, PUBLIC, PASS(obj) :: &
    GetTotalInterpolationPoints => obj_GetTotalInterpolationPoints
  !! Get Total Interpolation Points (WIP).
END TYPE PrismH1FE_

!----------------------------------------------------------------------------
!                                                    PrismH1FEPointer_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-29
! summary: Pointer wrapper for `PrismH1FE_`
!
! Holds one polymorphic pointer to a `PrismH1FE_` object. The pointer is
! null at first. Use the wrapper to build arrays of pointers.
!
! The wrapper does not own its target. The caller must keep an owning
! reference and free the target.
!
TYPE :: PrismH1FEPointer_
  CLASS(PrismH1FE_), POINTER :: ptr => NULL()
  !! Pointer to the element object. It is null at first.
END TYPE PrismH1FEPointer_

!----------------------------------------------------------------------------
!                                                 GetQuadraturePoints@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-09-05
! summary: Gets the quadrature points of the prism (not implemented)
!
! This routine is meant to return the quadrature points of the prism
! cell. It is not implemented yet. It does nothing, and in DEBUG mode it
! raises an under-development error.
!
! Examples
!
! - [test 1](|classes|H1FE/examples/Prism/PrismH1LagrangeFE_BaseGetQuadraturePoints_test_1.F90)
!
! See also: [[AbstractFE_]]

INTERFACE
  MODULE SUBROUTINE obj_GetQuadraturePoints(obj, quad)
    CLASS(PrismH1FE_), INTENT(INOUT) :: obj
    !! The finite element object.
    TYPE(QuadraturePoint_), INTENT(INOUT) :: quad
    !! The quadrature points of the cell. Not changed.
  END SUBROUTINE obj_GetQuadraturePoints
END INTERFACE

!----------------------------------------------------------------------------
!                                  GetFacetQuadraturePoints@QuadratureMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-09-05
! summary: Gets the quadrature points of a prism face (not implemented)
!
! This routine is meant to return the quadrature points on one face of
! the prism. It is not implemented yet. It does nothing, and in DEBUG
! mode it raises an under-development error.
!
! Examples
!
! - [test 1](|classes|H1FE/examples/Prism/PrismH1LagrangeFE_BaseGetFacetQuadraturePoints_test_1.F90)
!
! See also: [[AbstractFE_]]

INTERFACE
  MODULE SUBROUTINE obj_GetFacetQuadraturePoints(obj, quad, facetQuad, &
                                                 localFaceNumber)
    CLASS(PrismH1FE_), INTENT(INOUT) :: obj
    !! The finite element object.
    TYPE(QuadraturePoint_), INTENT(INOUT) :: quad
    !! The face points in the coordinates of the reference cell.
    !! Not changed.
    TYPE(QuadraturePoint_), INTENT(INOUT) :: facetQuad
    !! The face points in the coordinates of the reference face.
    !! Not changed.
    INTEGER(I4B), INTENT(IN) :: localFaceNumber
    !! The local face number, counted from one.
  END SUBROUTINE obj_GetFacetQuadraturePoints
END INTERFACE

!----------------------------------------------------------------------------
!                                                         SetOrder@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-17
! summary: Sets the quadrature order of the prism (not implemented)
!
! This routine is meant to set the order of the quadrature rule in each
! reference direction. It is not implemented yet. It does nothing, and in
! DEBUG mode it raises an under-development error.
!
! @note
! The stored order is not changed. A later `GetParam` call returns the
! old value.
! @endnote
!
! Examples
!
! - [test 1](|classes|H1FE/examples/Prism/PrismH1LagrangeFE_BaseSetQuadratureOrder_test_1.F90)
!
! See also: [[AbstractFE_]]

INTERFACE
  MODULE SUBROUTINE obj_SetQuadratureOrder(obj, order, order1, order2, order3)
    CLASS(PrismH1FE_), INTENT(INOUT) :: obj
    !! The finite element object.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: order(:)
    !! The quadrature order in each direction.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: order1
    !! The quadrature order in direction 1.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: order2
    !! The quadrature order in direction 2.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: order3
    !! The quadrature order in direction 3.
  END SUBROUTINE obj_SetQuadratureOrder
END INTERFACE

!----------------------------------------------------------------------------
!                                                   SetQuadratureType@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-17
! summary: Sets the quadrature type of the prism (not implemented)
!
! This routine is meant to set the type of the quadrature rule in each
! reference direction. It is not implemented yet. It does nothing, and in
! DEBUG mode it raises an under-development error.
!
! @note
! The stored type is not changed. A later `GetParam` call returns the
! old value.
! @endnote
!
! Examples
!
! - [test 1](|classes|H1FE/examples/Prism/PrismH1LagrangeFE_BaseSetQuadratureType_test_1.F90)
!
! See also: [[AbstractFE_]]

INTERFACE
  MODULE SUBROUTINE obj_SetQuadratureType( &
    obj, quadratureType, quadratureType1, quadratureType2, quadratureType3)
    CLASS(PrismH1FE_), INTENT(INOUT) :: obj
    !! The finite element object.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: quadratureType(:)
    !! The quadrature type in each direction.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: quadratureType1
    !! The quadrature type in direction 1.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: quadratureType2
    !! The quadrature type in direction 2.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: quadratureType3
    !! The quadrature type in direction 3.
  END SUBROUTINE obj_SetQuadratureType
END INTERFACE

!----------------------------------------------------------------------------
!                                        GetTotalInterpolationPoints@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-09-05
! summary: Returns the number of interpolation points (not implemented)
!
! This function is meant to return the number of interpolation points of
! a prism. The count depends on the given order and point type. It is
! not implemented yet. In DEBUG mode it raises an under-development
! error.
!
! @note
! `ans` is never set, so its value is undefined.
! @endnote
!
! Returns:
!   ans : INTEGER(I4B) - number of interpolation points
!
! Examples
!
! - [test 1](|classes|H1FE/examples/Prism/PrismH1LagrangeFE_BaseGetTotalInterpolationPoints_test_1.F90)
!
! See also: [[AbstractFE_]]

INTERFACE
  MODULE FUNCTION obj_GetTotalInterpolationPoints( &
    obj, order, ipType) RESULT(ans)
    CLASS(PrismH1FE_), INTENT(INOUT) :: obj
    !! The finite element object.
    INTEGER(I4B), INTENT(IN) :: order(:)
    !! The polynomial order, one entry per direction.
    INTEGER(I4B), INTENT(IN) :: ipType(:)
    !! The interpolation point type. Use the `TypeInterpolationOpt`
    !! constants.
    INTEGER(I4B) :: ans
    !! The number of interpolation points.
  END FUNCTION obj_GetTotalInterpolationPoints
END INTERFACE

!----------------------------------------------------------------------------
!                                              GetInterpolationPoints@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-09-05
! summary: Gets the interpolation points of the prism (not implemented)
!
! This routine is meant to return the interpolation points of a prism
! with the given vertex coordinates. It is not implemented yet. It does
! nothing, and in DEBUG mode it raises an under-development error.
!
! @note
! `ans`, `nrow` and `ncol` are never set, so their values are undefined.
! @endnote
!
! Examples
!
! - [test 1](|classes|H1FE/examples/Prism/PrismH1LagrangeFE_BaseGetInterpolationPoints_test_1.F90)
!
! See also: [[AbstractFE_]]

INTERFACE
  MODULE SUBROUTINE obj_GetInterpolationPoints( &
    obj, xij, ans, nrow, ncol, order, ipType, alpha, beta, lambda)
    CLASS(PrismH1FE_), INTENT(INOUT) :: obj
    !! The finite element object.
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! The coordinates of the element nodes. Each column is one node.
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! The interpolation points. The data goes in `ans(1:nrow, 1:ncol)`.
    INTEGER(I4B), INTENT(OUT) :: nrow
    !! The number of rows written to `ans`.
    INTEGER(I4B), INTENT(OUT) :: ncol
    !! The number of columns written to `ans`.
    INTEGER(I4B), INTENT(IN) :: order(:)
    !! The polynomial order, one entry per direction.
    INTEGER(I4B), INTENT(IN) :: ipType(:)
    !! The interpolation point type. Use the `TypeInterpolationOpt`
    !! constants.
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha(:)
    !! The Jacobi parameter alpha, one entry per direction.
    REAL(DFP), OPTIONAL, INTENT(IN) :: beta(:)
    !! The Jacobi parameter beta, one entry per direction.
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda(:)
    !! The ultraspherical parameter, one entry per direction.
  END SUBROUTINE obj_GetInterpolationPoints
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE PrismH1FE_Class
