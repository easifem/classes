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
! summary: PyramidH1FE public interfaces
!
! Defines the finite element type, its pointer wrapper and the procedures
! declared in this module. Implementations reside in the corresponding H1FE
! submodule.
!
MODULE PyramidH1FE_Class
USE AbstractFE_Class, ONLY: AbstractFE_
USE BaseType, ONLY: QuadraturePoint_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: LGT

IMPLICIT NONE

PRIVATE

PUBLIC :: PyramidH1FE_
PUBLIC :: PyramidH1FEPointer_

CHARACTER(*), PARAMETER :: modName = "PyramidH1FE_Class"

!----------------------------------------------------------------------------
!                                                           PyramidH1FE_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-29
! summary: Abstract H1 finite element on a pyramid
!
! `PyramidH1FE_` extends `AbstractFE_`. It adds no data components. It
! is abstract, so use a concrete extension such as `PyramidH1LagrangeFE_`.
!
! The type declares bindings for quadrature and interpolation points.
! All of them are placeholders that are not implemented yet. In DEBUG
! mode they raise an under-development error.
!
! Examples
!
! - [test 1](|classes|H1FE/examples/Pyramid/PyramidH1LagrangeFE_BaseGetQuadraturePoints_test_1.F90)
! - [test 2](|classes|H1FE/examples/Pyramid/PyramidH1LagrangeFE_BaseGetFacetQuadraturePoints_test_1.F90)
!
TYPE, ABSTRACT, EXTENDS(AbstractFE_) :: PyramidH1FE_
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
END TYPE PyramidH1FE_

!----------------------------------------------------------------------------
!                                                    PyramidH1FEPointer_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-29
! summary: Pointer wrapper for `PyramidH1FE_`
!
! The wrapper holds one polymorphic pointer to a `PyramidH1FE_` object.
! The pointer is null at first. Use the wrapper to build arrays of
! pointers.
!
! The wrapper does not own its target. The caller must keep an owning
! reference and free the target.
!
TYPE :: PyramidH1FEPointer_
  CLASS(PyramidH1FE_), POINTER :: ptr => NULL()
  !! Pointer to the element object. It is null at first.
END TYPE PyramidH1FEPointer_

!----------------------------------------------------------------------------
!                                                 GetQuadraturePoints@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-09-05
! summary: Get quadrature points of the cell (WIP)
!
! This routine is meant to return the quadrature points of the pyramid.
! It is not implemented yet.
!
! @note
! The routine is a placeholder. It leaves all its arguments unchanged.
! In DEBUG mode it raises an under-development error.
! @endnote
!
! Examples
!
! - [test 1](|classes|H1FE/examples/Pyramid/PyramidH1LagrangeFE_BaseGetQuadraturePoints_test_1.F90)
!
! See also: [[AbstractFE_]]

INTERFACE
  MODULE SUBROUTINE obj_GetQuadraturePoints(obj, quad)
    CLASS(PyramidH1FE_), INTENT(INOUT) :: obj
    !! Pyramid element.
    TYPE(QuadraturePoint_), INTENT(INOUT) :: quad
    !! Quadrature points of the cell. Not changed.
  END SUBROUTINE obj_GetQuadraturePoints
END INTERFACE

!----------------------------------------------------------------------------
!                                  GetFacetQuadraturePoints@QuadratureMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-09-05
! summary: Get quadrature points of a facet (WIP)
!
! This routine is meant to return the quadrature points of one face of
! the pyramid. It is not implemented yet.
!
! @note
! The routine is a placeholder. It leaves all its arguments unchanged.
! In DEBUG mode it raises an under-development error.
! @endnote
!
! Examples
!
! - [test 1](|classes|H1FE/examples/Pyramid/PyramidH1LagrangeFE_BaseGetFacetQuadraturePoints_test_1.F90)
!
! See also: [[AbstractFE_]]

INTERFACE
  MODULE SUBROUTINE obj_GetFacetQuadraturePoints(obj, quad, facetQuad, &
                                                 localFaceNumber)
    CLASS(PyramidH1FE_), INTENT(INOUT) :: obj
    !! Pyramid element.
    TYPE(QuadraturePoint_), INTENT(INOUT) :: quad
    !! Quadrature points of the cell. Not changed.
    TYPE(QuadraturePoint_), INTENT(INOUT) :: facetQuad
    !! Quadrature points of the face. Not changed.
    INTEGER(I4B), INTENT(IN) :: localFaceNumber
    !! Local face number, counted from 1. Not used.
  END SUBROUTINE obj_GetFacetQuadraturePoints
END INTERFACE

!----------------------------------------------------------------------------
!                                                         SetOrder@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-17
! summary: Set the quadrature order of the pyramid element (WIP)
!
! This routine is a placeholder. It does not set anything yet.
! In DEBUG mode it raises an under-development error.
!
! @note
! The dummy arguments are not used by the current implementation.
! @endnote
!
! Examples
!
! - [test 1](|classes|H1FE/examples/Pyramid/PyramidH1LagrangeFE_BaseSetQuadratureOrder_test_1.F90)
!
! See also: [[AbstractFE_]]

INTERFACE
  MODULE SUBROUTINE obj_SetQuadratureOrder(obj, order, order1, order2, order3)
    CLASS(PyramidH1FE_), INTENT(INOUT) :: obj
    !! Finite element object.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: order(:)
    !! Quadrature orders, one for each reference direction.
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
! summary: Set the quadrature type of the pyramid element (WIP)
!
! This routine is a placeholder. It does not set anything yet.
! In DEBUG mode it raises an under-development error.
!
! @note
! The dummy arguments are not used by the current implementation.
! @endnote
!
! Examples
!
! - [test 1](|classes|H1FE/examples/Pyramid/PyramidH1LagrangeFE_BaseSetQuadratureType_test_1.F90)
!
! See also: [[AbstractFE_]]

INTERFACE
  MODULE SUBROUTINE obj_SetQuadratureType( &
    obj, quadratureType, quadratureType1, quadratureType2, quadratureType3)
    CLASS(PyramidH1FE_), INTENT(INOUT) :: obj
    !! Finite element object.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: quadratureType(:)
    !! Quadrature types, one for each reference direction.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: quadratureType1
    !! Quadrature type in direction 1.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: quadratureType2
    !! Quadrature type in direction 2.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: quadratureType3
    !! Quadrature type in direction 3.
  END SUBROUTINE obj_SetQuadratureType
END INTERFACE

!----------------------------------------------------------------------------
!                                        GetTotalInterpolationPoints@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-09-05
! summary: Get the number of interpolation points of the pyramid (WIP)
!
! This function is a placeholder. It does not compute the number yet.
! In DEBUG mode it raises an under-development error.
! The result `ans` is not assigned.
!
! @note
! The dummy arguments are not used by the current implementation.
! @endnote
!
! Returns:
! ans : INTEGER(I4B) - number of interpolation points
!
! Examples
!
! - [test 1](|classes|H1FE/examples/Pyramid/PyramidH1LagrangeFE_BaseGetTotalInterpolationPoints_test_1.F90)
!
! See also: [[AbstractFE_]]

INTERFACE
  MODULE FUNCTION obj_GetTotalInterpolationPoints( &
    obj, order, ipType) RESULT(ans)
    CLASS(PyramidH1FE_), INTENT(INOUT) :: obj
    !! Finite element object.
    INTEGER(I4B), INTENT(IN) :: order(:)
    !! Polynomial orders, one for each reference direction.
    INTEGER(I4B), INTENT(IN) :: ipType(:)
    !! Interpolation point types. Use the `TypeInterpolationOpt` constants.
    INTEGER(I4B) :: ans
    !! Number of interpolation points.
  END FUNCTION obj_GetTotalInterpolationPoints
END INTERFACE

!----------------------------------------------------------------------------
!                                              GetInterpolationPoints@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-09-05
! summary: Get the interpolation points of the pyramid (WIP)
!
! This routine is a placeholder. It does not compute any points yet.
! In DEBUG mode it raises an under-development error.
! The arguments `ans`, `nrow` and `ncol` are not assigned.
!
! @note
! The dummy arguments are not used by the current implementation.
! @endnote
!
! Examples
!
! - [test 1](|classes|H1FE/examples/Pyramid/PyramidH1LagrangeFE_BaseGetInterpolationPoints_test_1.F90)
!
! See also: [[AbstractFE_]]

INTERFACE
  MODULE SUBROUTINE obj_GetInterpolationPoints( &
    obj, xij, ans, nrow, ncol, order, ipType, alpha, beta, lambda)
    CLASS(PyramidH1FE_), INTENT(INOUT) :: obj
    !! Finite element object.
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! Coordinates of the element nodes, one node in each column.
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! Interpolation points. Only `ans(1:nrow, 1:ncol)` is meaningful.
    INTEGER(I4B), INTENT(OUT) :: nrow
    !! Number of rows written to `ans`.
    INTEGER(I4B), INTENT(OUT) :: ncol
    !! Number of columns written to `ans`.
    INTEGER(I4B), INTENT(IN) :: order(:)
    !! Polynomial orders, one for each reference direction.
    INTEGER(I4B), INTENT(IN) :: ipType(:)
    !! Interpolation point types. Use the `TypeInterpolationOpt` constants.
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha(:)
    !! Jacobi `alpha` parameters, one for each reference direction.
    REAL(DFP), OPTIONAL, INTENT(IN) :: beta(:)
    !! Jacobi `beta` parameters, one for each reference direction.
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda(:)
    !! Ultraspherical `lambda` parameters, one for each reference direction.
  END SUBROUTINE obj_GetInterpolationPoints
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE PyramidH1FE_Class
