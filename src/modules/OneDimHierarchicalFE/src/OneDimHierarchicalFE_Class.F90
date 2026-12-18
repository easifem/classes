! This program is a part of EASIFEM library
! Copyright (C) 2020-2021  Vikas Sharma, Ph.D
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

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-29
! summary: OneDimHierarchicalFE public interfaces
!
! Defines the finite element type, its pointer wrapper and the procedures
! declared in this module. Implementations reside in the corresponding
! submodule.
!
MODULE OneDimHierarchicalFE_Class
USE AbstractOneDimFE_Class, ONLY: AbstractOneDimFE_
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: ElemShapedata_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: LGT
IMPLICIT NONE
PRIVATE

PUBLIC :: OneDimHierarchicalFE_
PUBLIC :: OneDimHierarchicalFEPointer_
PUBLIC :: FiniteElementDeallocate
PUBLIC :: OneDimHierarchicalFEPointer

!----------------------------------------------------------------------------
!                                                      OneDimHierarchicalFE_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-29
! summary: One-dimensional finite element with a hierarchical basis
!
! Extends [[AbstractOneDimFE_]]. It adds no data components. It inherits
! the state and the basis options of its parent. It overrides
! `GetLocalElemShapeData` to use the hierarchical basis.
!
! Use `OneDimHierarchicalFEPointer` to allocate an element. The caller
! owns the element. Call its `DEALLOCATE` binding to reset it. Then use
! the intrinsic `DEALLOCATE` on the pointer.
!
! Examples
!
! - [test 1](|classes|OneDimHierarchicalFE/examples/OneDimHierarchicalFE_EmptyConstructor_test_1.F90)
! - [test 2](|classes|OneDimHierarchicalFE/examples/OneDimHierarchicalFE_Constructor_test_1.F90)
!
! See also: [[OneDimHierarchicalFEPointer_]]
!
TYPE, EXTENDS(AbstractOneDimFE_) :: OneDimHierarchicalFE_
CONTAINS
  PRIVATE
  PROCEDURE, PUBLIC, PASS(obj) :: GetLocalElemShapeData => &
    obj_GetLocalElemShapeData
  !! Get the shape data of the hierarchical basis on the reference line.
END TYPE OneDimHierarchicalFE_

!----------------------------------------------------------------------------
!                                               OneDimHierarchicalFEPointer_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-29
! summary: Pointer wrapper for `OneDimHierarchicalFE_`
!
! Holds one pointer to a `OneDimHierarchicalFE_` object. Use it to build
! arrays of pointers, because Fortran has no array of pointers.
!
! The pointer `ptr` is null by default. The wrapper does not own its
! target. Keep another reference to the target if you must deallocate it.
!
TYPE :: OneDimHierarchicalFEPointer_
  CLASS(OneDimHierarchicalFE_), POINTER :: ptr => NULL()
  !! Pointer to the finite element; null by default.
END TYPE OneDimHierarchicalFEPointer_

!----------------------------------------------------------------------------
!                                          GetLocalElemShapeData@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-08-15
! summary: Get the shape data of the hierarchical basis on the reference line
!
! Computes the values and the reference derivatives of the hierarchical
! basis functions at the points of `quad`. It stores them, with the
! quadrature weights, in `elemsd`.
!
! This routine does not map the data to the physical element.
!
! Examples
!
! - [test 1](|classes|OneDimHierarchicalFE/examples/OneDimHierarchicalFE_Shapes_test_1.F90)
!
! See also: [[AbstractOneDimFE_]]

INTERFACE
  MODULE SUBROUTINE obj_GetLocalElemShapeData(obj, elemsd, quad)
    CLASS(OneDimHierarchicalFE_), INTENT(INOUT) :: obj
    !! The finite element.
    TYPE(ElemShapedata_), INTENT(INOUT) :: elemsd
    !! Shape data on the reference line; filled on return.
    TYPE(QuadraturePoint_), INTENT(IN) :: quad
    !! Quadrature points and weights on the reference line.
  END SUBROUTINE obj_GetLocalElemShapeData
END INTERFACE

!----------------------------------------------------------------------------
!                                               OneDimHierarchicalFE@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-06-24
! summary: Allocate an uninitialized hierarchical finite element
!
! Allocates a new `OneDimHierarchicalFE_` and returns a pointer to it.
! The element is not initialized, so `isInit` is false.
!
! The caller owns the new element. Call its `DEALLOCATE` binding to reset
! it. Then use the intrinsic `DEALLOCATE` on the pointer.
!
! Returns:
!   ans : POINTER to the new, uninitialized `OneDimHierarchicalFE_`
!
! Examples
!
! - [test 1](|classes|OneDimHierarchicalFE/examples/OneDimHierarchicalFE_EmptyConstructor_test_1.F90)
!
! See also: [[OneDimHierarchicalFE_]]

INTERFACE OneDimHierarchicalFEPointer
  MODULE FUNCTION obj_OneDimHierarchicalFEPointer1() RESULT(ans)
    TYPE(OneDimHierarchicalFE_), POINTER :: ans
    !! Pointer to the new, uninitialized element.
  END FUNCTION obj_OneDimHierarchicalFEPointer1
END INTERFACE OneDimHierarchicalFEPointer

!----------------------------------------------------------------------------
!                                               OneDimHierarchicalFE@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-06-24
! summary: Allocate and initialize a hierarchical finite element
!
! Allocates a new `OneDimHierarchicalFE_` and returns a pointer to it.
! The element is scalar and uses the `"Hierarchical"` interpolation.
! It is initialized with `baseContinuity` and `order`.
!
! The caller owns the new element. Call its `DEALLOCATE` binding to reset
! it. Then use the intrinsic `DEALLOCATE` on the pointer.
!
! Returns:
!   ans : POINTER to the new, initialized `OneDimHierarchicalFE_`
!
! Examples
!
! - [test 1](|classes|OneDimHierarchicalFE/examples/OneDimHierarchicalFE_Constructor_test_1.F90)
!
! See also: [[OneDimHierarchicalFE_]]

INTERFACE OneDimHierarchicalFEPointer
  MODULE FUNCTION obj_OneDimHierarchicalFEPointer2(baseContinuity, order) &
    RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: order
    !! Polynomial order of the element.
    CHARACTER(*), INTENT(IN) :: baseContinuity
    !! Continuity of the basis, for example `"H1"`.
    TYPE(OneDimHierarchicalFE_), POINTER :: ans
    !! Pointer to the new, initialized element.
  END FUNCTION obj_OneDimHierarchicalFEPointer2
END INTERFACE OneDimHierarchicalFEPointer

!----------------------------------------------------------------------------
!                                                         Deallocate@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-06-24
! summary: Reset every element of a vector and deallocate the vector
!
! Resets each element of `obj` with its `DEALLOCATE` binding. Then it
! deallocates `obj`. It does nothing if `obj` is not allocated.
!
! Examples
!
! - [test 1](|classes|OneDimHierarchicalFE/examples/OneDimHierarchicalFE_Deallocate_test_1.F90)
!
! See also: [[OneDimHierarchicalFE_]]

INTERFACE FiniteElementDeallocate
  MODULE SUBROUTINE Deallocate_Vector(obj)
    TYPE(OneDimHierarchicalFE_), ALLOCATABLE :: obj(:)
    !! Allocatable vector of finite elements; deallocated on exit.
  END SUBROUTINE Deallocate_Vector
END INTERFACE FiniteElementDeallocate

!----------------------------------------------------------------------------
!                                                         Deallocate@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-09-09
! summary: Reset the targets of a pointer vector and deallocate it
!
! Does nothing if `obj` is not allocated. Otherwise, it resets the target
! of each element whose `ptr` is associated and nullifies that `ptr`.
! Then it deallocates `obj`.
!
! @note
! The targets themselves are not deallocated. Keep another reference to
! each target if you must deallocate it later.
! @endnote
!
! Examples
!
! - [test 1](|classes|OneDimHierarchicalFE/examples/OneDimHierarchicalFE_Deallocate_test_1.F90)
!
! See also: [[OneDimHierarchicalFE_]]

INTERFACE FiniteElementDeallocate
  MODULE SUBROUTINE Deallocate_Ptr_Vector(obj)
    TYPE(OneDimHierarchicalFEPointer_), ALLOCATABLE :: obj(:)
    !! Allocatable vector of pointer wrappers; deallocated on exit.
  END SUBROUTINE Deallocate_Ptr_Vector
END INTERFACE FiniteElementDeallocate

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE OneDimHierarchicalFE_Class
