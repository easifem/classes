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
! summary: HexahedronH1HierarchicalFE public interfaces
!
! Defines the finite element type, its pointer wrapper and the procedures
! declared in this module. Implementations reside in the corresponding
! submodule.
!
MODULE HexahedronH1HierarchicalFE_Class
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: ElemShapeData_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: LGT
USE HexahedronH1FE_Class, ONLY: HexahedronH1FE_

IMPLICIT NONE

PRIVATE

PUBLIC :: HexahedronH1HierarchicalFE_
PUBLIC :: HexahedronH1HierarchicalFEPointer_
PUBLIC :: HexahedronH1HierarchicalFEPointer

PUBLIC :: FiniteElementDeallocate

!----------------------------------------------------------------------------
!                                                HexahedronH1HierarchicalFE_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-29
! summary: HexahedronH1HierarchicalFE finite element interfaces
!
! Hierarchical finite element on a hexahedron (H1 conforming).
! It extends [[HexahedronH1FE_]] and adds no data components.
! It inherits the state and basis options of the parent type.
!
! The type overrides three bindings: `GetLocalElemShapeData`,
! `GetGlobalElemShapeData` and `SetOrder`.
! The submodule implements none of them yet.
!
! @warning
! In a DEBUG build, the three overridden bindings raise an
! under-development error. In other builds they do nothing.
! @endwarning
!
! Use `HexahedronH1HierarchicalFEPointer` to allocate an object.
! The caller owns the allocation.
! To free it, call its `DEALLOCATE` binding, then the intrinsic
! `DEALLOCATE`.
!
! Examples
!
! - [test 1](|classes|HexahedronH1HierarchicalFE/examples/HexahedronH1HierarchicalFE_EmptyConstructor_test_1.F90)
!
! See also: [[HexahedronH1FE_]], [[AbstractFE_]]
TYPE, EXTENDS(HexahedronH1FE_) :: HexahedronH1HierarchicalFE_
CONTAINS
  PROCEDURE, PUBLIC, PASS(obj) :: GetLocalElemShapeData => &
    obj_GetLocalElemShapeData
  !! Get Local Elem Shape Data (WIP).
  PROCEDURE, PUBLIC, PASS(obj) :: GetGlobalElemShapeData => &
    obj_GetGlobalElemShapeData
  !! Get Global Elem Shape Data (WIP).
  PROCEDURE, PUBLIC, PASS(obj) :: SetOrder => obj_SetOrder
  !! Set Order (WIP).
END TYPE HexahedronH1HierarchicalFE_

!----------------------------------------------------------------------------
!                                         HexahedronH1HierarchicalFEPointer_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-29
! summary: Nullable HexahedronH1HierarchicalFE pointer wrapper
!
! Wraps a pointer to [[HexahedronH1HierarchicalFE_]], so that you can
! build arrays of pointers.
! The wrapper does not own its target.
! Keep an owning reference to free the target later.
!
! See also: [[HexahedronH1HierarchicalFE_]]
TYPE :: HexahedronH1HierarchicalFEPointer_
  CLASS(HexahedronH1HierarchicalFE_), POINTER :: ptr => NULL()
  !! Pointer to the finite element; null by default.
END TYPE HexahedronH1HierarchicalFEPointer_

!----------------------------------------------------------------------------
!                                  HexahedronH1HierarchicalFEPointer@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-07-12
! summary: Allocate an uninitialized finite element target
!
! Allocates a new, uninitialized `HexahedronH1HierarchicalFE_` object.
! It does not initiate the object.
!
! The caller owns the allocation.
! To free it, call the `DEALLOCATE` binding of the object, then the
! intrinsic `DEALLOCATE` on the pointer.
!
! Returns:
!   ans : TYPE(HexahedronH1HierarchicalFE_) - pointer to the new object
!
! Examples
!
! - [test 1](|classes|HexahedronH1HierarchicalFE/examples/HexahedronH1HierarchicalFE_EmptyConstructor_test_1.F90)
!
! See also: [[HexahedronH1HierarchicalFE_]]

INTERFACE HexahedronH1HierarchicalFEPointer
  MODULE FUNCTION obj_HexahedronH1HierarchicalFEPointer1() RESULT(ans)
    TYPE(HexahedronH1HierarchicalFE_), POINTER :: ans
    !! Allocated finite element target returned to the caller.
  END FUNCTION obj_HexahedronH1HierarchicalFEPointer1
END INTERFACE HexahedronH1HierarchicalFEPointer

!----------------------------------------------------------------------------
!                                                      HierarchicalFE@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-06-24
! summary: Configured pointer constructor (WIP)
!
! Should allocate and initiate a `HexahedronH1HierarchicalFE_` object
! from the given order and quadrature options.
! This is not implemented yet.
!
! In a DEBUG build, it raises an under-development error.
! In other builds, it allocates `ans` and leaves the object
! uninitialized.
!
! @warning
! The returned object is not initiated. Do not use it as a configured
! element.
! @endwarning
!
! Returns:
!   ans : TYPE(HexahedronH1HierarchicalFE_) - pointer to the new,
!   uninitialized object
!
! Examples
!
! - [test 1](|classes|HexahedronH1HierarchicalFE/examples/HexahedronH1HierarchicalFE_Constructor_test_1.F90)
!
! See also: [[HexahedronH1HierarchicalFE_]]

INTERFACE HexahedronH1HierarchicalFEPointer
  MODULE FUNCTION obj_HexahedronH1HierarchicalFEPointer2( &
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
    TYPE(HexahedronH1HierarchicalFE_), POINTER :: ans
    !! Allocated finite element target returned to the caller.
  END FUNCTION obj_HexahedronH1HierarchicalFEPointer2
END INTERFACE HexahedronH1HierarchicalFEPointer

!----------------------------------------------------------------------------
!                                                          Deallocate@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-06-24
! summary: Deallocates a vector of `HexahedronH1HierarchicalFE_` objects
!
! Resets each element of `obj` and then deallocates the vector.
! If `obj` is not allocated, nothing happens.
! This is a specific procedure of the generic `FiniteElementDeallocate`.
!
! Examples
!
! - [test 1](|classes|HexahedronH1HierarchicalFE/examples/HexahedronH1HierarchicalFE_Deallocate_test_1.F90)
!
! See also: [[Deallocate_Ptr_Vector]]

INTERFACE FiniteElementDeallocate
  MODULE SUBROUTINE Deallocate_Vector(obj)
    TYPE(HexahedronH1HierarchicalFE_), ALLOCATABLE, INTENT(INOUT) :: obj(:)
    !! Allocatable finite element value vector to reset and deallocate.
  END SUBROUTINE Deallocate_Vector
END INTERFACE FiniteElementDeallocate

!----------------------------------------------------------------------------
!                                                          Deallocate@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-09-09
! summary: Deallocates a vector of `HexahedronH1HierarchicalFEPointer_`
!
! Resets the target of each associated pointer, nullifies the pointer and
! then deallocates the vector `obj`.
! If `obj` is not allocated, nothing happens.
! This is a specific procedure of the generic `FiniteElementDeallocate`.
!
! @note
! The routine does not free the targets.
! Use the intrinsic `DEALLOCATE` on them if you own them.
! @endnote
!
! Examples
!
! - [test 1](|classes|HexahedronH1HierarchicalFE/examples/HexahedronH1HierarchicalFE_Deallocate_test_1.F90)
!
! See also: [[Deallocate_Vector]]

INTERFACE FiniteElementDeallocate
  MODULE SUBROUTINE Deallocate_Ptr_Vector(obj)
    TYPE(HexahedronH1HierarchicalFEPointer_), ALLOCATABLE, &
      INTENT(INOUT) :: obj(:)
    !! Allocatable pointer-wrapper vector; target allocations are not freed.
  END SUBROUTINE Deallocate_Ptr_Vector
END INTERFACE FiniteElementDeallocate

!----------------------------------------------------------------------------
!                                               GetLocalElemShapeData@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-08-15
! summary: Gets the shape data on the reference hexahedron (WIP)
!
! Should fill `elemsd` with the shape functions and their derivatives
! at the quadrature points `quad` of the reference element.
! This is not implemented yet.
!
! In a DEBUG build, it raises an under-development error.
! In other builds, it does nothing and leaves `elemsd` unchanged.
!
! Examples
!
! - [test 1](|classes|HexahedronH1HierarchicalFE/examples/HexahedronH1HierarchicalFE_GetLocalElemShapeData_test_1.F90)
!
! See also: [[AbstractFE_:GetLocalElemShapeData]]

INTERFACE
  MODULE SUBROUTINE obj_GetLocalElemShapeData(obj, elemsd, quad)
    CLASS(HexahedronH1HierarchicalFE_), INTENT(INOUT) :: obj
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
! summary: Sets the approximation order of the element (WIP)
!
! Should set the order of the element from `order`, or from the
! separate cell, face and edge orders.
! This is not implemented yet.
!
! In a DEBUG build, it raises an under-development error.
! In other builds, it does nothing and leaves `obj` unchanged.
!
! Examples
!
! - [test 1](|classes|HexahedronH1HierarchicalFE/examples/HexahedronH1HierarchicalFE_SetOrder_test_1.F90)
!
! See also: [[AbstractFE_:SetOrder]]

INTERFACE
  MODULE SUBROUTINE obj_SetOrder( &
    obj, order, anisoOrder, cellOrder, faceOrder, edgeOrder, tCell, tFace, &
    tEdge, errCheck)
    CLASS(HexahedronH1HierarchicalFE_), INTENT(INOUT) :: obj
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
! summary: Gets the shape data on a physical hexahedron (WIP)
!
! Should map the shape data `elemsd` from the reference element to the
! physical element with nodal coordinates `xij`.
! The geometry shape data `geoelemsd` must be ready before the call.
! This is not implemented yet.
!
! In a DEBUG build, it raises an under-development error.
! In other builds, it does nothing and leaves `elemsd` unchanged.
!
! Examples
!
! - [test 1](|classes|HexahedronH1HierarchicalFE/examples/HexahedronH1HierarchicalFE_GetGlobalElemShapeData_test_1.F90)
!
! See also: [[AbstractFE_:GetGlobalElemShapeData]]

INTERFACE
  MODULE SUBROUTINE obj_GetGlobalElemShapeData(obj, elemsd, xij, geoelemsd)
    CLASS(HexahedronH1HierarchicalFE_), INTENT(INOUT) :: obj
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

END MODULE HexahedronH1HierarchicalFE_Class
