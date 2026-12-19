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
! summary: TetrahedronH1HierarchicalFE public interfaces
!
! Defines the finite element type, its pointer wrapper and the procedures
! declared in this module. Implementations reside in the corresponding
! submodule.
!
MODULE TetrahedronH1HierarchicalFE_Class
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: ElemShapeData_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: LGT
USE TetrahedronH1FE_Class, ONLY: TetrahedronH1FE_
IMPLICIT NONE
PRIVATE

PUBLIC :: TetrahedronH1HierarchicalFE_
PUBLIC :: TetrahedronH1HierarchicalFEPointer_
PUBLIC :: TetrahedronH1HierarchicalFEPointer

PUBLIC :: FiniteElementDeallocate

!----------------------------------------------------------------------------
!                                                TetrahedronH1HierarchicalFE_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-29
! summary: TetrahedronH1HierarchicalFE finite element interfaces
!
! H1 hierarchical finite element on a tetrahedron.
! It extends `TetrahedronH1FE_` and adds no data components.
! It overrides `GetLocalElemShapeData`, `GetGlobalElemShapeData` and
! `SetOrder`. These three routines are placeholders and are not
! implemented yet. In DEBUG mode each one raises an "under development"
! error.
!
! Examples
!
! - [test 1](|classes|TetrahedronH1HierarchicalFE/examples/TetrahedronH1HierarchicalFE_EmptyConstructor_test_1.F90)
!
TYPE, EXTENDS(TetrahedronH1FE_) :: TetrahedronH1HierarchicalFE_
CONTAINS
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: GetLocalElemShapeData => &
    obj_GetLocalElemShapeData
  !! Get Local Elem Shape Data (WIP).
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: GetGlobalElemShapeData => &
    obj_GetGlobalElemShapeData
  !! Get Global Elem Shape Data (WIP).
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: SetOrder => obj_SetOrder
  !! Set Order (WIP).
END TYPE TetrahedronH1HierarchicalFE_

!----------------------------------------------------------------------------
!                                         TetrahedronH1HierarchicalFEPointer_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-29
! summary: Nullable TetrahedronH1HierarchicalFE pointer wrapper
!
! Holds a pointer to a `TetrahedronH1HierarchicalFE_`. It is useful for
! arrays of pointers.
! The wrapper does not own its target. Keep another reference to the
! target if you must deallocate it.
!
TYPE :: TetrahedronH1HierarchicalFEPointer_
  CLASS(TetrahedronH1HierarchicalFE_), POINTER :: ptr => NULL()
  !! pointer to the element; null by default
END TYPE TetrahedronH1HierarchicalFEPointer_

!----------------------------------------------------------------------------
!                                  TetrahedronH1HierarchicalFEPointer@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-07-12
! summary: Allocates an empty `TetrahedronH1HierarchicalFE_`
!
! Allocates a new `TetrahedronH1HierarchicalFE_` and returns a pointer to
! it. The element is not initiated.
!
! @note
! The caller owns the pointer. Call `ans%DEALLOCATE()` to reset the
! element. Then free it with the intrinsic `DEALLOCATE`.
! @endnote
!
! Returns:
!   ans : TYPE(TetrahedronH1HierarchicalFE_), POINTER - the new element
!
! Examples
!
! - [test 1](|classes|TetrahedronH1HierarchicalFE/examples/TetrahedronH1HierarchicalFE_EmptyConstructor_test_1.F90)
!
! See also: [[AbstractFE_]]

INTERFACE TetrahedronH1HierarchicalFEPointer
  MODULE FUNCTION obj_TetrahedronH1HierarchicalFEPointer1() RESULT(ans)
    TYPE(TetrahedronH1HierarchicalFE_), POINTER :: ans
    !! Allocated finite element target returned to the caller.
  END FUNCTION obj_TetrahedronH1HierarchicalFEPointer1
END INTERFACE TetrahedronH1HierarchicalFEPointer

!----------------------------------------------------------------------------
!                                  TetrahedronH1HierarchicalFEPointer@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-17
! summary: Allocates and initiates a `TetrahedronH1HierarchicalFE_`
!
! Allocates a new scalar finite element and initiates it.
!
! The element has the topology `Tetrahedron`, the continuity `"H1"` and
! the basis family `"Hierarchical"`. The cell, the four faces and the six
! edges all have the degree `order`. The routine reads `quadratureOrder`
! as the accuracy order of the quadrature rule. It reads the first entry
! of each quadrature array.
!
! @note
! The caller owns the pointer. Call `ans%DEALLOCATE()` to reset the
! element. Then free it with the intrinsic `DEALLOCATE`.
! @endnote
!
! Returns:
!   ans : `TYPE(TetrahedronH1HierarchicalFE_), POINTER` - the new element
!
! Examples
!
! - [test 1](|classes|TetrahedronH1HierarchicalFE/examples/TetrahedronH1HierarchicalFE_Constructor_test_1.F90)
!
! See also: [[AbstractFE_]]

INTERFACE TetrahedronH1HierarchicalFEPointer
  MODULE FUNCTION obj_TetrahedronH1HierarchicalFEPointer2( &
    order, nsd, cellOrient, quadratureType, quadratureOrder, &
    quadratureAlpha, quadratureBeta, quadratureLambda) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: order
    !! polynomial degree of the cell, the faces and the edges
    INTEGER(I4B), INTENT(IN) :: nsd
    !! number of spatial dimensions
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: cellOrient(:)
    !! cell orientation flags
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: quadratureType(:)
    !! quadrature rule type
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: quadratureOrder(:)
    !! quadrature accuracy order
    REAL(DFP), OPTIONAL, INTENT(IN) :: quadratureAlpha(:)
    !! Jacobi parameter `alpha` of the quadrature rule
    REAL(DFP), OPTIONAL, INTENT(IN) :: quadratureBeta(:)
    !! Jacobi parameter `beta` of the quadrature rule
    REAL(DFP), OPTIONAL, INTENT(IN) :: quadratureLambda(:)
    !! ultraspherical parameter `lambda` of the quadrature rule
    TYPE(TetrahedronH1HierarchicalFE_), POINTER :: ans
    !! pointer to the new, initiated element
  END FUNCTION obj_TetrahedronH1HierarchicalFEPointer2
END INTERFACE TetrahedronH1HierarchicalFEPointer

!----------------------------------------------------------------------------
!                                                          Deallocate@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-19
! summary: Deallocates a vector of `TetrahedronH1HierarchicalFE_` objects
!
! Resets each element of `obj` and then deallocates the vector.
! If `obj` is not allocated, nothing happens.
! This is a specific procedure of the generic `FiniteElementDeallocate`.
!
! Examples
!
! - [test 1](|classes|TetrahedronH1HierarchicalFE/examples/TetrahedronH1HierarchicalFE_Deallocate_test_1.F90)
!
! See also: [[Deallocate_Ptr_Vector]]

INTERFACE FiniteElementDeallocate
  MODULE SUBROUTINE Deallocate_Vector(obj)
    TYPE(TetrahedronH1HierarchicalFE_), ALLOCATABLE, INTENT(INOUT) :: obj(:)
    !! Allocatable finite element value vector to reset and deallocate.
  END SUBROUTINE Deallocate_Vector
END INTERFACE FiniteElementDeallocate

!----------------------------------------------------------------------------
!                                                          Deallocate@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-19
! summary: Deallocates a vector of `TetrahedronH1HierarchicalFEPointer_`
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
! - [test 1](|classes|TetrahedronH1HierarchicalFE/examples/TetrahedronH1HierarchicalFE_Deallocate_test_1.F90)
!
! See also: [[Deallocate_Vector]]

INTERFACE FiniteElementDeallocate
  MODULE SUBROUTINE Deallocate_Ptr_Vector(obj)
    TYPE(TetrahedronH1HierarchicalFEPointer_), ALLOCATABLE, &
      INTENT(INOUT) :: obj(:)
    !! Allocatable pointer-wrapper vector; target allocations are not freed.
  END SUBROUTINE Deallocate_Ptr_Vector
END INTERFACE FiniteElementDeallocate

!----------------------------------------------------------------------------
!                                               GetLocalElemShapeData@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-08-15
! summary: Get local element shape data (not implemented yet)
!
! This routine is a placeholder. It does not compute any shape data.
! In DEBUG mode it raises an "under development" error.
! In release mode it does nothing.
!
! @warning
! Do not call this routine yet. `elemsd` is left unchanged.
! @endwarning
!
! Examples
!
! - [test 1](|classes|TetrahedronH1HierarchicalFE/examples/TetrahedronH1HierarchicalFE_GetLocalElemShapeData_test_1.F90)
!   shows the placeholder call
!
! See also: [[AbstractFE_]]

INTERFACE
  MODULE SUBROUTINE obj_GetLocalElemShapeData(obj, elemsd, quad)
    CLASS(TetrahedronH1HierarchicalFE_), INTENT(INOUT) :: obj
    !! the finite element
    TYPE(ElemShapedata_), INTENT(INOUT) :: elemsd
    !! the shape data; not touched by the placeholder
    TYPE(QuadraturePoint_), INTENT(INOUT) :: quad
    !! the quadrature points; not used by the placeholder
  END SUBROUTINE obj_GetLocalElemShapeData
END INTERFACE

!----------------------------------------------------------------------------
!                                                         GetOrder@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-07-12
! summary: Set the polynomial order (not implemented yet)
!
! This routine is a placeholder. It does not set any order.
! In DEBUG mode it raises an "under development" error.
! In release mode it does nothing.
!
! @warning
! Do not call this routine yet. `obj` is left unchanged.
! @endwarning
!
! Examples
!
! - [test 1](|classes|TetrahedronH1HierarchicalFE/examples/TetrahedronH1HierarchicalFE_SetOrder_test_1.F90)
!   shows the placeholder call
!
! See also: [[AbstractFE_]]

INTERFACE
  MODULE SUBROUTINE obj_SetOrder( &
    obj, order, anisoOrder, cellOrder, faceOrder, edgeOrder, tCell, tFace, &
    tEdge, errCheck)
    CLASS(TetrahedronH1HierarchicalFE_), INTENT(INOUT) :: obj
    !! the finite element
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: order
    !! isotropic polynomial order; not used by the placeholder
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: anisoOrder(:)
    !! anisotropic orders, one per direction; not used by the placeholder
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: cellOrder(:)
    !! cell orders; not used by the placeholder
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: faceOrder(:, :)
    !! face orders, three rows and one column per face; not used
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: edgeOrder(:)
    !! edge orders; not used by the placeholder
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: tCell
    !! number of active entries in `cellOrder`; not used
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: tFace
    !! number of active columns in `faceOrder`; not used
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: tEdge
    !! number of active entries in `edgeOrder`; not used
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: errCheck
    !! if true, validates the input; not used by the placeholder
  END SUBROUTINE obj_SetOrder
END INTERFACE

!----------------------------------------------------------------------------
!                                          GetGlobalElemShapeData@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-08-15
! summary: Get global element shape data (not implemented yet)
!
! This routine is a placeholder. It does not compute any shape data.
! In DEBUG mode it raises an "under development" error.
! In release mode it does nothing.
!
! @warning
! Do not call this routine yet. `elemsd` is left unchanged.
! @endwarning
!
! Examples
!
! - [test 1](|classes|TetrahedronH1HierarchicalFE/examples/TetrahedronH1HierarchicalFE_GetGlobalElemShapeData_test_1.F90)
!   shows the placeholder call
!
! See also: [[AbstractFE_]]

INTERFACE
  MODULE SUBROUTINE obj_GetGlobalElemShapeData(obj, elemsd, xij, geoelemsd)
    CLASS(TetrahedronH1HierarchicalFE_), INTENT(INOUT) :: obj
    !! the finite element
    TYPE(ElemShapedata_), INTENT(INOUT) :: elemsd
    !! the shape data; not touched by the placeholder
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! nodal coordinates, one column per node; not used
    TYPE(ElemShapeData_), INTENT(INOUT) :: geoelemsd
    !! shape data of the geometry; not used by the placeholder
  END SUBROUTINE obj_GetGlobalElemShapeData
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE TetrahedronH1HierarchicalFE_Class
