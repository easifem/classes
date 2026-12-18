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
! summary: OneDimOrthogonalFE public interfaces
!
! Defines the finite element type, its pointer wrapper and the procedures
! declared in this module. Implementations reside in the corresponding
! submodule.
!
MODULE OneDimOrthogonalFE_Class
USE AbstractOneDimFE_Class, ONLY: AbstractOneDimFE_
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: ElemShapedata_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: LGT
IMPLICIT NONE
PRIVATE

PUBLIC :: OneDimOrthogonalFE_
PUBLIC :: OneDimOrthogonalFEPointer_
PUBLIC :: FiniteElementDeallocate
PUBLIC :: OneDimOrthogonalFEPointer

!----------------------------------------------------------------------------
!                                                        OneDimOrthogonalFE_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-29
! summary: One-dimensional finite element with an orthogonal basis
!
! `OneDimOrthogonalFE_` is a finite element on a line with an orthogonal
! polynomial basis.
! It extends [[AbstractOneDimFE_]] and adds no data components.
! The initialization state and the basis options come from the parent type.
! The type overrides only `GetLocalElemShapeData`.
!
! Use `OneDimOrthogonalFEPointer` to create an object on the heap.
! The caller owns the new object.
! To free it, call its `DEALLOCATE` binding first.
! Then call the intrinsic `DEALLOCATE` on the pointer.
!
! Examples
!
! - [test 1](|classes|OneDimOrthogonalFE/examples/OneDimOrthogonalFE_EmptyConstructor_test_1.F90)
!   creates an uninitialized object
! - [test 2](|classes|OneDimOrthogonalFE/examples/OneDimOrthogonalFE_Constructor_test_1.F90)
!   creates an initialized object
!
! See also: [[AbstractOneDimFE_]]
TYPE, EXTENDS(AbstractOneDimFE_) :: OneDimOrthogonalFE_
CONTAINS
  PRIVATE
  PROCEDURE, PUBLIC, PASS(obj) :: GetLocalElemShapeData => &
    obj_GetLocalElemShapeData
  !! Computes the shape data of the reference element at a quadrature rule
END TYPE OneDimOrthogonalFE_

!----------------------------------------------------------------------------
!                                               OneDimOrthogonalFEPointer_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-29
! summary: Nullable OneDimOrthogonalFE pointer wrapper
!
! Wraps a pointer to a [[OneDimOrthogonalFE_]] object.
! Use it to build arrays of pointers.
! The component `ptr` is null by default.
!
! @note
! The wrapper does not own its target.
! Keep another reference to the target if you must deallocate it later.
! @endnote
TYPE :: OneDimOrthogonalFEPointer_
  CLASS(OneDimOrthogonalFE_), POINTER :: ptr => NULL()
  !! Pointer to the finite element object
END TYPE OneDimOrthogonalFEPointer_

!----------------------------------------------------------------------------
!                                          GetLocalElemShapeData@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-08-15
! summary: Evaluate reference cell shape data
!
! Computes the shape data of the reference element at the points of `quad`.
! The shape data holds the basis values, their reference derivatives and
! the quadrature weights.
!
! The caller must prepare `quad` first.
! The routine does not map the data to the physical element.
!
! Examples
!
! - [test 1](|classes|OneDimOrthogonalFE/examples/OneDimOrthogonalFE_Shapes_test_1.F90)
!
! See also: [[AbstractOneDimFE_]]

INTERFACE
  MODULE SUBROUTINE obj_GetLocalElemShapeData(obj, elemsd, quad)
    CLASS(OneDimOrthogonalFE_), INTENT(INOUT) :: obj
    !! finite element object
    TYPE(ElemShapedata_), INTENT(INOUT) :: elemsd
    !! shape data at the points of `quad`
    TYPE(QuadraturePoint_), INTENT(IN) :: quad
    !! quadrature points on the reference element
  END SUBROUTINE obj_GetLocalElemShapeData
END INTERFACE

!----------------------------------------------------------------------------
!                                               OneDimOrthogonalFE@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-06-24
! summary: Allocate an uninitialized finite element target
!
! Allocates a new [[OneDimOrthogonalFE_]] object and returns a pointer to it.
! The object is not initiated.
! Call `Initiate` before you use it.
!
! The caller owns the object.
! To free it, call `ans%DEALLOCATE()`, then the intrinsic `DEALLOCATE`.
!
! Returns:
!   ans : TYPE(OneDimOrthogonalFE_), POINTER - the new object
!
! Examples
!
! - [test 1](|classes|OneDimOrthogonalFE/examples/OneDimOrthogonalFE_EmptyConstructor_test_1.F90)
!
! See also: [[OneDimOrthogonalFE_]]

INTERFACE OneDimOrthogonalFEPointer
  MODULE FUNCTION obj_OneDimOrthogonalFEPointer1() RESULT(ans)
    TYPE(OneDimOrthogonalFE_), POINTER :: ans
    !! the new, uninitialized object
  END FUNCTION obj_OneDimOrthogonalFEPointer1
END INTERFACE OneDimOrthogonalFEPointer

!----------------------------------------------------------------------------
!                                               OneDimOrthogonalFE@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-06-24
! summary: Allocate and initialize a finite element target
!
! Allocates a new [[OneDimOrthogonalFE_]] object, initiates it, and
! returns a pointer to it.
! The element is scalar and uses the `"Orthogonal"` base interpolation.
! The arguments `baseContinuity` and `order` set the rest of the basis.
!
! The caller owns the object.
! To free it, call `ans%DEALLOCATE()`, then the intrinsic `DEALLOCATE`.
!
! Returns:
!   ans : TYPE(OneDimOrthogonalFE_), POINTER - the new object
!
! Examples
!
! - [test 1](|classes|OneDimOrthogonalFE/examples/OneDimOrthogonalFE_Constructor_test_1.F90)
!
! See also: [[OneDimOrthogonalFE_]]

INTERFACE OneDimOrthogonalFEPointer
  MODULE FUNCTION obj_OneDimOrthogonalFEPointer2(baseContinuity, order) &
    RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: order
    !! polynomial order of the basis
    CHARACTER(*), INTENT(IN) :: baseContinuity
    !! continuity of the basis, for example `"H1"`
    TYPE(OneDimOrthogonalFE_), POINTER :: ans
    !! the new, initialized object
  END FUNCTION obj_OneDimOrthogonalFEPointer2
END INTERFACE OneDimOrthogonalFEPointer

!----------------------------------------------------------------------------
!                                                         Deallocate@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-06-24
! summary: Reset and deallocate a finite element value vector
!
! Deallocates an array of [[OneDimOrthogonalFE_]] objects.
!
! 1. It calls the `DEALLOCATE` binding of each element.
! 2. It deallocates the array.
!
! The routine does nothing if `obj` is not allocated.
!
! Examples
!
! - [test 1](|classes|OneDimOrthogonalFE/examples/OneDimOrthogonalFE_Deallocate_test_1.F90)
!
! See also: [[OneDimOrthogonalFE_]]

INTERFACE FiniteElementDeallocate
  MODULE SUBROUTINE Deallocate_Vector(obj)
    TYPE(OneDimOrthogonalFE_), ALLOCATABLE :: obj(:)
    !! array of finite elements, deallocated on exit
  END SUBROUTINE Deallocate_Vector
END INTERFACE FiniteElementDeallocate

!----------------------------------------------------------------------------
!                                                         Deallocate@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-09-09
! summary: Reset and detach a finite element pointer vector
!
! Deallocates an array of [[OneDimOrthogonalFEPointer_]] wrappers.
!
! 1. For each associated `ptr`, it calls the `DEALLOCATE` binding of the
!    target and nullifies `ptr`.
! 2. It deallocates the array.
!
! The routine does nothing if `obj` is not allocated.
!
! @note
! The routine does not free the targets themselves.
! Keep another reference to a target if you must deallocate it later.
! @endnote
!
! Examples
!
! - [test 1](|classes|OneDimOrthogonalFE/examples/OneDimOrthogonalFE_Deallocate_test_1.F90)
!
! See also: [[OneDimOrthogonalFEPointer_]]

INTERFACE FiniteElementDeallocate
  MODULE SUBROUTINE Deallocate_Ptr_Vector(obj)
    TYPE(OneDimOrthogonalFEPointer_), ALLOCATABLE :: obj(:)
    !! array of pointer wrappers, deallocated on exit
  END SUBROUTINE Deallocate_Ptr_Vector
END INTERFACE FiniteElementDeallocate

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE OneDimOrthogonalFE_Class
