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
! summary: PyramidH1HierarchicalFE public interfaces
!
! Defines the finite element type, its pointer wrapper and the procedures
! declared in this module. Implementations reside in the corresponding
! submodule.
!
MODULE PyramidH1HierarchicalFE_Class
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: ElemShapeData_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: LGT
USE PyramidH1FE_Class, ONLY: PyramidH1FE_

IMPLICIT NONE

PRIVATE

PUBLIC :: PyramidH1HierarchicalFE_
PUBLIC :: PyramidH1HierarchicalFEPointer_
PUBLIC :: PyramidH1HierarchicalFEPointer

PUBLIC :: FiniteElementDeallocate

!----------------------------------------------------------------------------
!                                                PyramidH1HierarchicalFE_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-29
! summary: Hierarchical H1 finite element on a pyramid
!
! This type extends `PyramidH1FE_` and adds no components. It inherits the
! initialization state and the basis options.
!
! The type overrides three bindings: `GetLocalElemShapeData`,
! `GetGlobalElemShapeData` and `SetOrder`. All three are placeholders
! that are not implemented yet.
!
! The pointer functions give the caller ownership of the new element.
! The generic `FiniteElementDeallocate` frees a vector of elements or of
! pointer wrappers.
!
TYPE, EXTENDS(PyramidH1FE_) :: PyramidH1HierarchicalFE_
CONTAINS
  PROCEDURE, PUBLIC, PASS(obj) :: GetLocalElemShapeData => &
    obj_GetLocalElemShapeData
  !! Get Local Elem Shape Data (WIP).
  PROCEDURE, PUBLIC, PASS(obj) :: GetGlobalElemShapeData => &
    obj_GetGlobalElemShapeData
  !! Get Global Elem Shape Data (WIP).
  PROCEDURE, PUBLIC, PASS(obj) :: SetOrder => obj_SetOrder
  !! Set Order (WIP).
END TYPE PyramidH1HierarchicalFE_

!----------------------------------------------------------------------------
!                                         PyramidH1HierarchicalFEPointer_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-29
! summary: Nullable PyramidH1HierarchicalFE pointer wrapper
!
! This type holds one pointer to a `PyramidH1HierarchicalFE_` element.
! It is used to build vectors of element pointers.
! The wrapper does not own its target. Keep another reference to the
! target if you need to deallocate it later.
!
TYPE :: PyramidH1HierarchicalFEPointer_
  CLASS(PyramidH1HierarchicalFE_), POINTER :: ptr => NULL()
END TYPE PyramidH1HierarchicalFEPointer_

!----------------------------------------------------------------------------
!                                  PyramidH1HierarchicalFEPointer@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-07-12
! summary: Allocate an empty pyramid element and return a pointer to it
!
! This function allocates a new `PyramidH1HierarchicalFE_` and returns a
! pointer to it. It does not initialize the element.
!
! The caller owns the pointer. When finished:
!
! 1. Call the `DEALLOCATE` binding of the element to reset it.
! 2. Use the intrinsic `DEALLOCATE` on the pointer.
!
! Returns:
! ans : TYPE(PyramidH1HierarchicalFE_) - pointer to the new element
!
! Examples
!
! - [test 1](|classes|PyramidH1HierarchicalFE/examples/PyramidH1HierarchicalFE_EmptyConstructor_test_1.F90)
!
! See also: [[AbstractFE_]]

INTERFACE PyramidH1HierarchicalFEPointer
  MODULE FUNCTION obj_PyramidH1HierarchicalFEPointer1() RESULT(ans)
    TYPE(PyramidH1HierarchicalFE_), POINTER :: ans
    !! Allocated finite element target returned to the caller.
  END FUNCTION obj_PyramidH1HierarchicalFEPointer1
END INTERFACE PyramidH1HierarchicalFEPointer

!----------------------------------------------------------------------------
!                                                      HierarchicalFE@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-06-24
! summary: Create a pyramid element from options (not implemented yet)
!
! This function is a placeholder. It should build a configured element
! from `order`, `nsd` and the quadrature options. Today it only allocates
! an uninitialized element and returns a pointer to it.
! In a DEBUG build it also raises an "under development" error.
!
! @note
! The returned element is not initialized, and the arguments are ignored.
! The caller owns the pointer.
! @endnote
!
! Returns:
! ans : TYPE(PyramidH1HierarchicalFE_) - pointer to the new element
!
! Examples
!
! - [test 1](|classes|PyramidH1HierarchicalFE/examples/PyramidH1HierarchicalFE_Constructor_test_1.F90)
!   shows the unsupported call
!
! See also: [[AbstractFE_]]

INTERFACE PyramidH1HierarchicalFEPointer
  MODULE FUNCTION obj_PyramidH1HierarchicalFEPointer2( &
    order, nsd, cellOrient, quadratureType, quadratureOrder, &
    quadratureAlpha, quadratureBeta, quadratureLambda) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: order
    !! Polynomial degree; scalar or directional input as declared.
    INTEGER(I4B), INTENT(IN) :: nsd
    !! Physical spatial dimension of the finite element.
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
    TYPE(PyramidH1HierarchicalFE_), POINTER :: ans
    !! Allocated finite element target returned to the caller.
  END FUNCTION obj_PyramidH1HierarchicalFEPointer2
END INTERFACE PyramidH1HierarchicalFEPointer

!----------------------------------------------------------------------------
!                                                          Deallocate@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-06-24
! summary: Deallocate a vector of pyramid elements
!
! This overload of `FiniteElementDeallocate` resets each element of `obj`
! and then deallocates the vector. If `obj` is not allocated, nothing
! happens.
!
! Examples
!
! - [test 1](|classes|PyramidH1HierarchicalFE/examples/PyramidH1HierarchicalFE_Deallocate_test_1.F90)
!
! See also: [[AbstractFE_]]

INTERFACE FiniteElementDeallocate
  MODULE SUBROUTINE Deallocate_Vector(obj)
    TYPE(PyramidH1HierarchicalFE_), ALLOCATABLE, INTENT(INOUT) :: obj(:)
    !! Allocatable finite element value vector to reset and deallocate.
  END SUBROUTINE Deallocate_Vector
END INTERFACE FiniteElementDeallocate

!----------------------------------------------------------------------------
!                                                          Deallocate@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-09-09
! summary: Deallocate a vector of wrappers of pyramid element pointers
!
! This overload of `FiniteElementDeallocate` resets the target of each
! associated pointer and nullifies the pointer. Then it deallocates the
! vector. If `obj` is not allocated, nothing happens.
!
! @note
! The routine does not free the targets. Use the intrinsic `DEALLOCATE`
! on them if you own them.
! @endnote
!
! Examples
!
! - [test 1](|classes|PyramidH1HierarchicalFE/examples/PyramidH1HierarchicalFE_Deallocate_test_1.F90)
!
! See also: [[AbstractFE_]]

INTERFACE FiniteElementDeallocate
  MODULE SUBROUTINE Deallocate_Ptr_Vector(obj)
    TYPE(PyramidH1HierarchicalFEPointer_), ALLOCATABLE, &
      INTENT(INOUT) :: obj(:)
    !! Allocatable pointer-wrapper vector; target allocations are not freed.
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
! - [test 1](|classes|PyramidH1HierarchicalFE/examples/PyramidH1HierarchicalFE_GetLocalElemShapeData_test_1.F90)
!   shows the unsupported call
!
! See also: [[AbstractFE_]]

INTERFACE
  MODULE SUBROUTINE obj_GetLocalElemShapeData(obj, elemsd, quad)
    CLASS(PyramidH1HierarchicalFE_), INTENT(INOUT) :: obj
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
! summary: Set the polynomial order of the pyramid element (not implemented)
!
! This routine is a placeholder. It does not set any order.
! In a DEBUG build it raises an "under development" error.
! In other builds it does nothing, and `obj` stays unchanged.
!
! @note
! Do not rely on `obj` after this call. All arguments are ignored.
! @endnote
!
! Examples
!
! - [test 1](|classes|PyramidH1HierarchicalFE/examples/PyramidH1HierarchicalFE_SetOrder_test_1.F90)
!   shows the unsupported call
!
! See also: [[AbstractFE_]]

INTERFACE
  MODULE SUBROUTINE obj_SetOrder( &
    obj, order, anisoOrder, cellOrder, faceOrder, edgeOrder, tCell, tFace, &
    tEdge, errCheck)
    CLASS(PyramidH1HierarchicalFE_), INTENT(INOUT) :: obj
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
! summary: Get global shape data on the pyramid (not implemented yet)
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
! - [test 1](|classes|PyramidH1HierarchicalFE/examples/PyramidH1HierarchicalFE_GetGlobalElemShapeData_test_1.F90)
!   shows the unsupported call
!
! See also: [[AbstractFE_]]

INTERFACE
  MODULE SUBROUTINE obj_GetGlobalElemShapeData(obj, elemsd, xij, geoelemsd)
    CLASS(PyramidH1HierarchicalFE_), INTENT(INOUT) :: obj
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

END MODULE PyramidH1HierarchicalFE_Class
