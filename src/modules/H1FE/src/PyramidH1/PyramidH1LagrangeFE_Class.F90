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
! summary: PyramidH1LagrangeFE public interfaces
!
! Defines the finite element type, its pointer wrapper and the procedures
! declared in this module. Implementations reside in the corresponding H1FE
! submodule.
!
MODULE PyramidH1LagrangeFE_Class
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: ElemShapeData_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: LGT
USE PyramidH1FE_Class, ONLY: PyramidH1FE_

IMPLICIT NONE

PRIVATE

PUBLIC :: PyramidH1LagrangeFE_
PUBLIC :: PyramidH1LagrangeFEPointer_
PUBLIC :: PyramidH1LagrangeFEPointer

PUBLIC :: FiniteElementDeallocate

CHARACTER(*), PARAMETER :: modName = "PyramidH1LagrangeFE_Class"

!----------------------------------------------------------------------------
!                                                    PyramidH1LagrangeFE_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-29
! summary: Lagrange H1 finite element on a pyramid
!
! This type extends `PyramidH1FE_`. It adds no data components. It
! inherits the initialization state and the basis options of the parent.
!
! The type overrides three bindings: `GetLocalElemShapeData`,
! `GetGlobalElemShapeData` and `SetOrder`. All three are placeholders.
! In DEBUG mode they raise an under-development error.
!
! The pointer constructors `PyramidH1LagrangeFEPointer` return a new
! target. The caller owns it. To free it, call its `DEALLOCATE` binding
! and then the intrinsic `DEALLOCATE`.
!
! Examples
!
! - [test 1](|classes|H1FE/examples/Pyramid/PyramidH1LagrangeFE_EmptyConstructor_test_1.F90)
!
TYPE, EXTENDS(PyramidH1FE_) :: PyramidH1LagrangeFE_
CONTAINS
  PROCEDURE, PUBLIC, PASS(obj) :: GetLocalElemShapeData => &
    obj_GetLocalElemShapeData
  !! Get local element shape data (WIP).
  PROCEDURE, PUBLIC, PASS(obj) :: GetGlobalElemShapeData => &
    obj_GetGlobalElemShapeData
  !! Get global element shape data (WIP).
  PROCEDURE, PUBLIC, PASS(obj) :: SetOrder => obj_SetOrder
  !! Set the order (WIP).
END TYPE PyramidH1LagrangeFE_

!----------------------------------------------------------------------------
!                                             PyramidH1LagrangeFEPointer_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-29
! summary: Nullable PyramidH1LagrangeFE pointer wrapper
!
! This type holds one pointer to a `PyramidH1LagrangeFE_` object. It lets
! you build arrays of pointers.
!
! The pointer `ptr` is null at the start. The wrapper does not own its
! target. Keep another reference to the target if you must deallocate it.
!
TYPE :: PyramidH1LagrangeFEPointer_
  CLASS(PyramidH1LagrangeFE_), POINTER :: ptr => NULL()
  !! Pointer to the finite element. It is null at the start.
END TYPE PyramidH1LagrangeFEPointer_

!----------------------------------------------------------------------------
!                                      PyramidH1LagrangeFEPointer@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-07-12
! summary: Allocate an empty pyramid Lagrange finite element
!
! This function allocates a new `PyramidH1LagrangeFE_` object. It does
! not initiate the object.
!
! The caller owns the result. To free it, call its `DEALLOCATE` binding
! and then the intrinsic `DEALLOCATE`.
!
! Returns:
! ans : TYPE(PyramidH1LagrangeFE_), POINTER - the new object
!
! Examples
!
! - [test 1](|classes|H1FE/examples/Pyramid/PyramidH1LagrangeFE_EmptyConstructor_test_1.F90)
!
! See also: [[AbstractFE_]]

INTERFACE PyramidH1LagrangeFEPointer
  MODULE FUNCTION obj_PyramidH1LagrangeFEPointer1() RESULT(ans)
    TYPE(PyramidH1LagrangeFE_), POINTER :: ans
    !! New finite element object, not initiated.
  END FUNCTION obj_PyramidH1LagrangeFEPointer1
END INTERFACE PyramidH1LagrangeFEPointer

!----------------------------------------------------------------------------
!                                                          LagrangeFE@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-06-24
! summary: Construct a pyramid Lagrange finite element from options (WIP)
!
! This function is a placeholder. It should allocate and initiate a
! `PyramidH1LagrangeFE_` object from the options. Today it does neither.
! In DEBUG mode it raises an under-development error.
! The result `ans` is not allocated.
!
! @note
! The dummy arguments are not used by the current implementation.
! @endnote
!
! Returns:
! ans : TYPE(PyramidH1LagrangeFE_), POINTER - the new object
!
! Examples
!
! - [test 1](|classes|H1FE/examples/Pyramid/PyramidH1LagrangeFE_Constructor_test_1.F90)
!
! See also: [[AbstractFE_]]

INTERFACE PyramidH1LagrangeFEPointer
  MODULE FUNCTION obj_PyramidH1LagrangeFEPointer2( &
    order, nsd, ipType, basisType, alpha, beta, lambda, cellOrient, &
    quadratureType, quadratureOrder, quadratureAlpha, quadratureBeta, &
    quadratureLambda) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: order
    !! Polynomial order of the element.
    INTEGER(I4B), INTENT(IN) :: nsd
    !! Spatial dimension of the element.
    INTEGER(I4B), INTENT(IN) :: ipType
    !! Interpolation point type. Use the `TypeInterpolationOpt` constants.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: basisType(:)
    !! Polynomial basis types. Use the `TypePolynomialOpt` constants.
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha(:)
    !! Jacobi `alpha` parameters, one for each reference direction.
    REAL(DFP), OPTIONAL, INTENT(IN) :: beta(:)
    !! Jacobi `beta` parameters, one for each reference direction.
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda(:)
    !! Ultraspherical `lambda` parameters, one for each reference direction.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: cellOrient(3)
    !! Orientation of the cell.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: quadratureType(:)
    !! Quadrature types, one for each reference direction.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: quadratureOrder(:)
    !! Quadrature orders, one for each reference direction.
    REAL(DFP), OPTIONAL, INTENT(IN) :: quadratureAlpha(:)
    !! Jacobi `alpha` parameters of the quadrature, one for each direction.
    REAL(DFP), OPTIONAL, INTENT(IN) :: quadratureBeta(:)
    !! Jacobi `beta` parameters of the quadrature, one for each direction.
    REAL(DFP), OPTIONAL, INTENT(IN) :: quadratureLambda(:)
    !! Ultraspherical parameters of the quadrature, one for each direction.
    TYPE(PyramidH1LagrangeFE_), POINTER :: ans
    !! New finite element object. It is not set by the current code.
  END FUNCTION obj_PyramidH1LagrangeFEPointer2
END INTERFACE PyramidH1LagrangeFEPointer

!----------------------------------------------------------------------------
!                                                          Deallocate@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-06-24
! summary: Deallocate a vector of pyramid Lagrange finite elements
!
! This overload of `FiniteElementDeallocate` is meant to reset each
! element of `obj` and then deallocate `obj`.
!
! @warning
! The procedure is declared but has no implementation in the submodule.
! A call fails at link time.
! @endwarning
!
! Examples
!
! - [test 1](|classes|H1FE/examples/Pyramid/PyramidH1LagrangeFE_Deallocate_test_1.F90)
!
! See also: [[AbstractFE_]]

INTERFACE FiniteElementDeallocate
  MODULE SUBROUTINE Deallocate_Vector(obj)
    TYPE(PyramidH1LagrangeFE_), ALLOCATABLE :: obj(:)
    !! Vector of finite elements to reset and deallocate.
  END SUBROUTINE Deallocate_Vector
END INTERFACE FiniteElementDeallocate

!----------------------------------------------------------------------------
!                                                          Deallocate@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-09-09
! summary: Deallocate a vector of pyramid Lagrange element pointers
!
! This overload of `FiniteElementDeallocate` is meant to deallocate the
! vector `obj` of pointer wrappers. It does not free the targets.
!
! @warning
! The procedure is declared but has no implementation in the submodule.
! A call fails at link time.
! @endwarning
!
! Examples
!
! - [test 1](|classes|H1FE/examples/Pyramid/PyramidH1LagrangeFE_Deallocate_test_1.F90)
!
! See also: [[AbstractFE_]]

INTERFACE FiniteElementDeallocate
  MODULE SUBROUTINE Deallocate_Ptr_Vector(obj)
    TYPE(PyramidH1LagrangeFEPointer_), ALLOCATABLE :: obj(:)
    !! Vector of pointer wrappers to deallocate. The targets stay allocated.
  END SUBROUTINE Deallocate_Ptr_Vector
END INTERFACE FiniteElementDeallocate

!----------------------------------------------------------------------------
!                                               GetLocalElemShapeData@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-08-15
! summary: Get local shape data on the pyramid (not implemented yet)
!
! This routine is a placeholder. It does not compute any shape data.
! In a DEBUG build it raises an "under development" error.
! In other builds it does nothing, and `elemsd` stays unchanged.
!
! @note
! Do not rely on `elemsd` after this call.
! @endnote
!
! Examples
!
! - [test 1](|classes|H1FE/examples/Pyramid/PyramidH1LagrangeFE_GetLocalElemShapeData_test_1.F90)
!   shows the unsupported call
!
! See also: [[AbstractFE_]]

INTERFACE
  MODULE SUBROUTINE obj_GetLocalElemShapeData(obj, elemsd, quad)
    CLASS(PyramidH1LagrangeFE_), INTENT(INOUT) :: obj
    !! Finite element object of the declared class.
    TYPE(ElemShapedata_), INTENT(INOUT) :: elemsd
    !! Cell shape data, or cell traces at a facet quadrature rule.
    TYPE(QuadraturePoint_), INTENT(INOUT) :: quad
    !! Cell quadrature, or reference cell points restricted to a facet.
  END SUBROUTINE obj_GetLocalElemShapeData
END INTERFACE

!----------------------------------------------------------------------------
!                                                         GetOrder@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-07-12
! summary: Set the approximation order of the pyramid (not implemented yet)
!
! This routine is a placeholder. It does not change any order.
! In a DEBUG build it raises an "under development" error.
! In other builds it does nothing, and `obj` stays unchanged.
!
! @note
! Do not rely on `obj` having an order after this call.
! @endnote
!
! Examples
!
! - [test 1](|classes|H1FE/examples/Pyramid/PyramidH1LagrangeFE_SetOrder_test_1.F90)
!   shows the unsupported call
!
! See also: [[AbstractFE_]]

INTERFACE
  MODULE SUBROUTINE obj_SetOrder( &
    obj, order, anisoOrder, cellOrder, faceOrder, edgeOrder, tCell, tFace, &
    tEdge, errCheck)
    CLASS(PyramidH1LagrangeFE_), INTENT(INOUT) :: obj
    !! Finite element object of the declared class.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: order
    !! Polynomial degree; scalar or directional input as declared.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: anisoOrder(:)
    !! Anisotropic approximation orders by reference direction.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: cellOrder(:)
    !! Cell approximation degrees; counts and broadcasting follow `BasisOpt_`.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: faceOrder(:, :)
    !! Facet approximation degrees; three rows and one column per facet.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: edgeOrder(:)
    !! Approximation orders on the edges.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: tCell
    !! Active size of cell order or orientation data.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: tFace
    !! Active number of face columns.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: tEdge
    !! Active size of edge data.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: errCheck
    !! Optional DEBUG validation control forwarded where supported.
  END SUBROUTINE obj_SetOrder
END INTERFACE

!----------------------------------------------------------------------------
!                                          GetGlobalElemShapeData@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-08-15
! summary: Get shape data in physical coordinates (not implemented yet)
!
! This routine is a placeholder. It does not compute any shape data.
! In a DEBUG build it raises an "under development" error.
! In other builds it does nothing, and `elemsd` stays unchanged.
!
! @note
! Do not rely on `elemsd` after this call.
! @endnote
!
! Examples
!
! - [test 1](|classes|H1FE/examples/Pyramid/PyramidH1LagrangeFE_GetGlobalElemShapeData_test_1.F90)
!   shows the unsupported call
!
! See also: [[AbstractFE_]]

INTERFACE
  MODULE SUBROUTINE obj_GetGlobalElemShapeData(obj, elemsd, xij, geoelemsd)
    CLASS(PyramidH1LagrangeFE_), INTENT(INOUT) :: obj
    !! Finite element object of the declared class.
    TYPE(ElemShapedata_), INTENT(INOUT) :: elemsd
    !! Cell shape data, or cell traces at a facet quadrature rule.
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! Physical geometry-node coordinates; coordinate directions are rows.
    TYPE(ElemShapeData_), INTENT(INOUT) :: geoelemsd
    !! Required prepared geometry shapes at matching reference points.
  END SUBROUTINE obj_GetGlobalElemShapeData
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE PyramidH1LagrangeFE_Class
