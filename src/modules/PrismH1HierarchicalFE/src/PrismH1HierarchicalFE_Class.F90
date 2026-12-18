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
! summary: PrismH1HierarchicalFE public interfaces
!
! Defines the finite element type, its pointer wrapper and the procedures
! declared in this module. Implementations reside in the corresponding
! submodule.
!
MODULE PrismH1HierarchicalFE_Class
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: ElemShapeData_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: LGT
USE PrismH1FE_Class, ONLY: PrismH1FE_

IMPLICIT NONE

PRIVATE

PUBLIC :: PrismH1HierarchicalFE_
PUBLIC :: PrismH1HierarchicalFEPointer_
PUBLIC :: PrismH1HierarchicalFEPointer

PUBLIC :: FiniteElementDeallocate

!----------------------------------------------------------------------------
!                                                PrismH1HierarchicalFE_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-29
! summary: PrismH1HierarchicalFE finite element interfaces
!
! `PrismH1HierarchicalFE_` extends `PrismH1FE_`. It adds no data
! components. It inherits the quadrature and interpolation-point
! bindings of `PrismH1FE_`. It adds the bindings for the shape data and
! the order.
!
! @note
! All the bindings of this type and of `PrismH1FE_` are placeholders.
! They do nothing, and in DEBUG mode they raise an under-development
! error.
! @endnote
!
! The pointer function `PrismH1HierarchicalFEPointer` allocates an empty
! object. The caller owns it. To free it, call its `DEALLOCATE` binding
! and then the intrinsic `DEALLOCATE`.
!
! Examples
!
! - [test 1](|classes|PrismH1HierarchicalFE/examples/PrismH1HierarchicalFE_EmptyConstructor_test_1.F90)
!
TYPE, EXTENDS(PrismH1FE_) :: PrismH1HierarchicalFE_
CONTAINS
  PROCEDURE, PUBLIC, PASS(obj) :: GetLocalElemShapeData => &
    obj_GetLocalElemShapeData
  !! Get Local Elem Shape Data (WIP).
  PROCEDURE, PUBLIC, PASS(obj) :: GetGlobalElemShapeData => &
    obj_GetGlobalElemShapeData
  !! Get Global Elem Shape Data (WIP).
  PROCEDURE, PUBLIC, PASS(obj) :: SetOrder => obj_SetOrder
  !! Set Order (WIP).
END TYPE PrismH1HierarchicalFE_

!----------------------------------------------------------------------------
!                                         PrismH1HierarchicalFEPointer_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-29
! summary: Pointer wrapper for `PrismH1HierarchicalFE_`
!
! The wrapper holds one polymorphic pointer to a `PrismH1HierarchicalFE_`
! object. The pointer is null at first. Use the wrapper to build arrays
! of pointers.
!
! The wrapper does not own its target. The caller must keep an owning
! reference and free the target.
!
TYPE :: PrismH1HierarchicalFEPointer_
  CLASS(PrismH1HierarchicalFE_), POINTER :: ptr => NULL()
  !! Pointer to the element object. It is null at first.
END TYPE PrismH1HierarchicalFEPointer_

!----------------------------------------------------------------------------
!                                  PrismH1HierarchicalFEPointer@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-07-12
! summary: Allocate an empty element and return a pointer to it
!
! This function allocates a new `PrismH1HierarchicalFE_` object. It does
! not initiate the object.
!
! The caller owns the allocation. To free it, call the `DEALLOCATE`
! binding of the object, then the intrinsic `DEALLOCATE` on the pointer.
!
! Returns:
! ans : TYPE(PrismH1HierarchicalFE_) - pointer to the new element
!
! Examples
!
! - [test 1](|classes|PrismH1HierarchicalFE/examples/PrismH1HierarchicalFE_EmptyConstructor_test_1.F90)
!
! See also: [[AbstractFE_]]

INTERFACE PrismH1HierarchicalFEPointer
  MODULE FUNCTION obj_PrismH1HierarchicalFEPointer1() RESULT(ans)
    TYPE(PrismH1HierarchicalFE_), POINTER :: ans
    !! Allocated finite element target returned to the caller.
  END FUNCTION obj_PrismH1HierarchicalFEPointer1
END INTERFACE PrismH1HierarchicalFEPointer

!----------------------------------------------------------------------------
!                                                      HierarchicalFE@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-06-24
! summary: Configured pointer constructor (WIP)
!
! This function is meant to allocate a hierarchical element and
! initiate it from the given order and quadrature data.
!
! @note
! It is not implemented yet. It only allocates an empty element and
! ignores all arguments. In DEBUG mode it also raises an
! under-development error.
! @endnote
!
! Returns:
! ans : TYPE(PrismH1HierarchicalFE_) - pointer to the new element
!
! Examples
!
! - [test 1](|classes|PrismH1HierarchicalFE/examples/PrismH1HierarchicalFE_Constructor_test_1.F90)
!
! See also: [[AbstractFE_]]

INTERFACE PrismH1HierarchicalFEPointer
  MODULE FUNCTION obj_PrismH1HierarchicalFEPointer2( &
    order, nsd, cellOrient, quadratureType, quadratureOrder, &
    quadratureAlpha, quadratureBeta, quadratureLambda) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: order
    !! Polynomial order of the element. Not used.
    INTEGER(I4B), INTENT(IN) :: nsd
    !! Spatial dimension. Not used.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: cellOrient(3)
    !! Orientation of the cell. Not used.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: quadratureType(:)
    !! Quadrature type in each direction. Not used.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: quadratureOrder(:)
    !! Quadrature order in each direction. Not used.
    REAL(DFP), OPTIONAL, INTENT(IN) :: quadratureAlpha(:)
    !! Jacobi `alpha` parameter in each direction. Not used.
    REAL(DFP), OPTIONAL, INTENT(IN) :: quadratureBeta(:)
    !! Jacobi `beta` parameter in each direction. Not used.
    REAL(DFP), OPTIONAL, INTENT(IN) :: quadratureLambda(:)
    !! Ultraspherical parameter in each direction. Not used.
    TYPE(PrismH1HierarchicalFE_), POINTER :: ans
    !! Pointer to the new element.
  END FUNCTION obj_PrismH1HierarchicalFEPointer2
END INTERFACE PrismH1HierarchicalFEPointer

!----------------------------------------------------------------------------
!                                                          Deallocate@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-06-24
! summary: Reset and deallocate a vector of elements
!
! This overload of `FiniteElementDeallocate` resets each element of `obj`
! and then deallocates the vector. If `obj` is not allocated, nothing
! happens.
!
! Examples
!
! - [test 1](|classes|PrismH1HierarchicalFE/examples/PrismH1HierarchicalFE_Deallocate_test_1.F90)
!
! See also: [[AbstractFE_]]

INTERFACE FiniteElementDeallocate
  MODULE SUBROUTINE Deallocate_Vector(obj)
    TYPE(PrismH1HierarchicalFE_), ALLOCATABLE, INTENT(INOUT) :: obj(:)
    !! Vector of elements to reset and deallocate.
  END SUBROUTINE Deallocate_Vector
END INTERFACE FiniteElementDeallocate

!----------------------------------------------------------------------------
!                                                          Deallocate@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-09-09
! summary: Deallocate a vector of pointer wrappers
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
! - [test 1](|classes|PrismH1HierarchicalFE/examples/PrismH1HierarchicalFE_Deallocate_test_1.F90)
!
! See also: [[AbstractFE_]]

INTERFACE FiniteElementDeallocate
  MODULE SUBROUTINE Deallocate_Ptr_Vector(obj)
    TYPE(PrismH1HierarchicalFEPointer_), ALLOCATABLE, &
      INTENT(INOUT) :: obj(:)
    !! Vector of pointer wrappers to deallocate. The targets stay allocated.
  END SUBROUTINE Deallocate_Ptr_Vector
END INTERFACE FiniteElementDeallocate

!----------------------------------------------------------------------------
!                                               GetLocalElemShapeData@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-08-15
! summary: Get shape data on the reference prism (WIP)
!
! This routine is meant to compute the shape functions and their
! derivatives on the reference prism at the points of `quad`.
!
! @note
! It is not implemented yet. It does nothing and leaves `elemsd`
! unchanged. In DEBUG mode it raises an under-development error.
! @endnote
!
! Examples
!
! - [test 1](|classes|PrismH1HierarchicalFE/examples/PrismH1HierarchicalFE_GetLocalElemShapeData_test_1.F90)
!
! See also: [[AbstractFE_]]

INTERFACE
  MODULE SUBROUTINE obj_GetLocalElemShapeData(obj, elemsd, quad)
    CLASS(PrismH1HierarchicalFE_), INTENT(INOUT) :: obj
    !! Hierarchical prism element.
    TYPE(ElemShapedata_), INTENT(INOUT) :: elemsd
    !! Shape data on the reference prism.
    TYPE(QuadraturePoint_), INTENT(INOUT) :: quad
    !! Quadrature points on the reference prism.
  END SUBROUTINE obj_GetLocalElemShapeData
END INTERFACE

!----------------------------------------------------------------------------
!                                                         GetOrder@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-07-12
! summary: Set the polynomial order of the element (WIP)
!
! This routine is meant to set the order of the cell, the faces and the
! edges of the element.
!
! @note
! It is not implemented yet. It does nothing and ignores all arguments.
! In DEBUG mode it raises an under-development error.
! @endnote
!
! Examples
!
! - [test 1](|classes|PrismH1HierarchicalFE/examples/PrismH1HierarchicalFE_SetOrder_test_1.F90)
!
! See also: [[AbstractFE_]]

INTERFACE
  MODULE SUBROUTINE obj_SetOrder( &
    obj, order, anisoOrder, cellOrder, faceOrder, edgeOrder, tCell, tFace, &
    tEdge, errCheck)
    CLASS(PrismH1HierarchicalFE_), INTENT(INOUT) :: obj
    !! Hierarchical prism element.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: order
    !! Isotropic order. Not used.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: anisoOrder(:)
    !! Order in each reference direction. Not used.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: cellOrder(:)
    !! Order of the cell. Not used.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: faceOrder(:, :)
    !! Order of each face, one column per face. Not used.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: edgeOrder(:)
    !! Order of each edge. Not used.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: tCell
    !! Number of entries used in `cellOrder`. Not used.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: tFace
    !! Number of columns used in `faceOrder`. Not used.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: tEdge
    !! Number of entries used in `edgeOrder`. Not used.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: errCheck
    !! Switch for extra checks. Not used.
  END SUBROUTINE obj_SetOrder
END INTERFACE

!----------------------------------------------------------------------------
!                                          GetGlobalElemShapeData@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-08-15
! summary: Get shape data on a physical prism (WIP)
!
! This routine is meant to map the shape data `elemsd` from the
! reference prism to the physical prism with nodes `xij`.
!
! @note
! It is not implemented yet. It does nothing and leaves `elemsd`
! unchanged. In DEBUG mode it raises an under-development error.
! @endnote
!
! Examples
!
! - [test 1](|classes|PrismH1HierarchicalFE/examples/PrismH1HierarchicalFE_GetGlobalElemShapeData_test_1.F90)
!
! See also: [[AbstractFE_]]

INTERFACE
  MODULE SUBROUTINE obj_GetGlobalElemShapeData(obj, elemsd, xij, geoelemsd)
    CLASS(PrismH1HierarchicalFE_), INTENT(INOUT) :: obj
    !! Hierarchical prism element.
    TYPE(ElemShapedata_), INTENT(INOUT) :: elemsd
    !! Shape data on the reference prism. It is mapped to the physical prism.
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! Nodal coordinates of the physical prism. Each column is one node.
    TYPE(ElemShapeData_), INTENT(INOUT) :: geoelemsd
    !! Shape data of the geometry on the reference prism.
  END SUBROUTINE obj_GetGlobalElemShapeData
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE PrismH1HierarchicalFE_Class
