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
! summary: PrismH1LagrangeFE public interfaces
!
! Defines the finite element type, its pointer wrapper and the procedures
! declared in this module. Implementations reside in the corresponding H1FE
! submodule.
!
MODULE PrismH1LagrangeFE_Class
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: ElemShapeData_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: LGT
USE PrismH1FE_Class, ONLY: PrismH1FE_

IMPLICIT NONE

PRIVATE

PUBLIC :: PrismH1LagrangeFE_
PUBLIC :: PrismH1LagrangeFEPointer_
PUBLIC :: PrismH1LagrangeFEPointer

PUBLIC :: FiniteElementDeallocate

CHARACTER(*), PARAMETER :: modName = "PrismH1LagrangeFE_Class"

!----------------------------------------------------------------------------
!                                                    PrismH1LagrangeFE_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-29
! summary: Lagrange H1 finite element on a prism
!
! `PrismH1LagrangeFE_` extends `PrismH1FE_`. It adds no data components.
! It inherits the quadrature and interpolation-point bindings of
! `PrismH1FE_`. It adds the bindings for the shape data and the order.
!
! @note
! All the bindings of this type and of `PrismH1FE_` are placeholders.
! They do nothing, and in DEBUG mode they raise an under-development
! error.
! @endnote
!
! The pointer function `PrismH1LagrangeFEPointer` allocates an empty
! object. The caller owns it. To free it, call its `DEALLOCATE` binding
! and then the intrinsic `DEALLOCATE`.
!
! Examples
!
! - [test 1](|classes|H1FE/examples/Prism/PrismH1LagrangeFE_EmptyConstructor_test_1.F90)
!
TYPE, EXTENDS(PrismH1FE_) :: PrismH1LagrangeFE_
CONTAINS
  PROCEDURE, PUBLIC, PASS(obj) :: GetLocalElemShapeData => &
    obj_GetLocalElemShapeData
  !! Get Local Elem Shape Data (WIP).
  PROCEDURE, PUBLIC, PASS(obj) :: GetGlobalElemShapeData => &
    obj_GetGlobalElemShapeData
  !! Get Global Elem Shape Data (WIP).
  PROCEDURE, PUBLIC, PASS(obj) :: SetOrder => obj_SetOrder
  !! Set Order (WIP).
END TYPE PrismH1LagrangeFE_

!----------------------------------------------------------------------------
!                                             PrismH1LagrangeFEPointer_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-29
! summary: Pointer wrapper for `PrismH1LagrangeFE_`
!
! The wrapper holds one pointer to a `PrismH1LagrangeFE_` object.
! The pointer is null at first.
!
! Use the wrapper to build arrays of pointers. It does not own its
! target. The caller must keep an owning reference. The caller must
! also free the target.
!
TYPE :: PrismH1LagrangeFEPointer_
  CLASS(PrismH1LagrangeFE_), POINTER :: ptr => NULL()
  !! Pointer to the element object. It is null at first.
END TYPE PrismH1LagrangeFEPointer_

!----------------------------------------------------------------------------
!                                      PrismH1LagrangeFEPointer@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-07-12
! summary: Allocate an empty element and return a pointer to it
!
! This function allocates a new `PrismH1LagrangeFE_` object. It does not
! initiate the object.
!
! The caller owns the allocation. To free it, call the `DEALLOCATE`
! binding of the object, then the intrinsic `DEALLOCATE` on the pointer.
!
! Returns:
! ans : TYPE(PrismH1LagrangeFE_) - pointer to the new element
!
! Examples
!
! - [test 1](|classes|H1FE/examples/Prism/PrismH1LagrangeFE_EmptyConstructor_test_1.F90)
!
! See also: [[AbstractFE_]]

INTERFACE PrismH1LagrangeFEPointer
  MODULE FUNCTION obj_PrismH1LagrangeFEPointer1() RESULT(ans)
    TYPE(PrismH1LagrangeFE_), POINTER :: ans
    !! Allocated finite element target returned to the caller.
  END FUNCTION obj_PrismH1LagrangeFEPointer1
END INTERFACE PrismH1LagrangeFEPointer

!----------------------------------------------------------------------------
!                                                          LagrangeFE@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-06-24
! summary: Allocate a configured element and return a pointer (WIP)
!
! This function should allocate an element and set its order,
! interpolation points and quadrature rule. It should then return a
! pointer to the element. It is not implemented yet.
!
! @note
! The function is a placeholder. It does not allocate `ans`, so the
! returned pointer is undefined. In DEBUG mode it raises an
! under-development error.
! @endnote
!
! Returns:
! ans : TYPE(PrismH1LagrangeFE_) - pointer to the new element
!
! Examples
!
! - [test 1](|classes|H1FE/examples/Prism/PrismH1LagrangeFE_Constructor_test_1.F90)
!
! See also: [[AbstractFE_]]

INTERFACE PrismH1LagrangeFEPointer
  MODULE FUNCTION obj_PrismH1LagrangeFEPointer2( &
    order, nsd, ipType, basisType, alpha, beta, lambda, cellOrient, &
    quadratureType, quadratureOrder, quadratureAlpha, quadratureBeta, &
    quadratureLambda) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: order
    !! Polynomial degree; scalar or directional input as declared.
    INTEGER(I4B), INTENT(IN) :: nsd
    !! Physical spatial dimension of the finite element.
    INTEGER(I4B), INTENT(IN) :: ipType
    !! Interpolation point type code; use TypeInterpolationOpt constants.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: basisType(:)
    !! Polynomial basis type code(s); use TypePolynomialOpt constants.
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha(:)
    !! Jacobi alpha parameters by reference direction.
    REAL(DFP), OPTIONAL, INTENT(IN) :: beta(:)
    !! Jacobi beta parameters by reference direction.
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda(:)
    !! Ultraspherical parameters by reference direction.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: cellOrient(3)
    !! Cell orientation data; conventions depend on element topology.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: quadratureType(:)
    !! Quadrature rule type codes by reference direction.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: quadratureOrder(:)
    !! Quadrature accuracy orders by reference direction.
    REAL(DFP), OPTIONAL, INTENT(IN) :: quadratureAlpha(:)
    !! Quadrature Jacobi alpha parameters by direction.
    REAL(DFP), OPTIONAL, INTENT(IN) :: quadratureBeta(:)
    !! Quadrature Jacobi beta parameters by direction.
    REAL(DFP), OPTIONAL, INTENT(IN) :: quadratureLambda(:)
    !! Quadrature ultraspherical parameters by direction.
    TYPE(PrismH1LagrangeFE_), POINTER :: ans
    !! Allocated finite element target returned to the caller.
  END FUNCTION obj_PrismH1LagrangeFEPointer2
END INTERFACE PrismH1LagrangeFEPointer

!----------------------------------------------------------------------------
!                                                          Deallocate@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-06-24
! summary: Deallocate a vector of elements (not implemented)
!
! This overload is meant to reset and deallocate an allocatable vector
! of `PrismH1LagrangeFE_` objects. It is declared as a generic overload
! of `FiniteElementDeallocate`.
!
! @warning
! The procedure has no implementation in the submodule. A call fails at
! link time.
! @endwarning
!
! Examples
!
! - [test 1](|classes|H1FE/examples/Prism/PrismH1LagrangeFE_Deallocate_test_1.F90)
!
! See also: [[AbstractFE_]]

INTERFACE FiniteElementDeallocate
  MODULE SUBROUTINE Deallocate_Vector(obj)
    TYPE(PrismH1LagrangeFE_), ALLOCATABLE :: obj(:)
    !! Allocatable finite element value vector to reset and deallocate.
  END SUBROUTINE Deallocate_Vector
END INTERFACE FiniteElementDeallocate

!----------------------------------------------------------------------------
!                                                          Deallocate@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-09-09
! summary: Deallocate a vector of pointer wrappers (not implemented)
!
! This overload is meant to release a vector of
! `PrismH1LagrangeFEPointer_` wrappers. It is declared as a generic
! overload of `FiniteElementDeallocate`.
!
! @warning
! The procedure has no implementation in the submodule. A call fails at
! link time.
! @endwarning
!
! Examples
!
! - [test 1](|classes|H1FE/examples/Prism/PrismH1LagrangeFE_Deallocate_test_1.F90)
!
! See also: [[AbstractFE_]]

INTERFACE FiniteElementDeallocate
  MODULE SUBROUTINE Deallocate_Ptr_Vector(obj)
    TYPE(PrismH1LagrangeFEPointer_), ALLOCATABLE :: obj(:)
    !! Allocatable pointer-wrapper vector; target allocations are not freed.
  END SUBROUTINE Deallocate_Ptr_Vector
END INTERFACE FiniteElementDeallocate

!----------------------------------------------------------------------------
!                                               GetLocalElemShapeData@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-08-15
! summary: Get the shape data on the reference element (WIP)
!
! This routine is meant to compute the shape data of the element at the
! quadrature points `quad`. It is not implemented yet.
!
! @note
! The routine is a placeholder. It does not change `elemsd`. In DEBUG
! mode it raises an under-development error.
! @endnote
!
! Examples
!
! - [test 1](|classes|H1FE/examples/Prism/PrismH1LagrangeFE_GetLocalElemShapeData_test_1.F90)
!
! See also: [[AbstractFE_]]

INTERFACE
  MODULE SUBROUTINE obj_GetLocalElemShapeData(obj, elemsd, quad)
    CLASS(PrismH1LagrangeFE_), INTENT(INOUT) :: obj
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
! summary: Set the polynomial order of the element (WIP)
!
! This routine is meant to set the approximation order of the element.
! It is not implemented yet.
!
! @note
! The routine is a placeholder. It does not change `obj`. In DEBUG mode
! it raises an under-development error.
! @endnote
!
! Examples
!
! - [test 1](|classes|H1FE/examples/Prism/PrismH1LagrangeFE_SetOrder_test_1.F90)
!
! See also: [[AbstractFE_]]

INTERFACE
  MODULE SUBROUTINE obj_SetOrder( &
    obj, order, anisoOrder, cellOrder, faceOrder, edgeOrder, tCell, tFace, &
    tEdge, errCheck)
    CLASS(PrismH1LagrangeFE_), INTENT(INOUT) :: obj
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
! summary: Get the shape data mapped to a physical element (WIP)
!
! This routine is meant to compute the shape data of the element in
! physical coordinates. It is not implemented yet.
!
! @note
! The routine is a placeholder. It does not change `elemsd`. In DEBUG
! mode it raises an under-development error.
! @endnote
!
! Examples
!
! - [test 1](|classes|H1FE/examples/Prism/PrismH1LagrangeFE_GetGlobalElemShapeData_test_1.F90)
!
! See also: [[AbstractFE_]]

INTERFACE
  MODULE SUBROUTINE obj_GetGlobalElemShapeData(obj, elemsd, xij, geoelemsd)
    CLASS(PrismH1LagrangeFE_), INTENT(INOUT) :: obj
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

END MODULE PrismH1LagrangeFE_Class
