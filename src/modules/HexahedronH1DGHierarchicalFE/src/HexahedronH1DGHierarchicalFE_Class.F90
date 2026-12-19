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
! summary: HexahedronH1DGHierarchicalFE public interfaces
!
! Defines the finite element type, its pointer wrapper and the procedures
! declared in this module. Implementations reside in the corresponding H1DGFE
! submodule.
!
MODULE HexahedronH1DGHierarchicalFE_Class
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: LGT
USE HexahedronH1HierarchicalFE_Class, ONLY: HexahedronH1HierarchicalFE_
IMPLICIT NONE
PRIVATE

PUBLIC :: HexahedronH1DGHierarchicalFE_
PUBLIC :: HexahedronH1DGHierarchicalFEPointer_
PUBLIC :: HexahedronH1DGHierarchicalFEPointer

!----------------------------------------------------------------------------
!                                              HexahedronH1DGHierarchicalFE_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-29
! summary: HexahedronH1DGHierarchicalFE finite element interfaces
!
! Discontinuous Galerkin (DG) hierarchical finite element on a
! hexahedron. It extends [[HexahedronH1HierarchicalFE_]] and adds no
! data components. It inherits the state and basis options of the
! parent type.
!
! The type overrides two bindings: `FixOrientOfNptrs` and
! `SetOrientation`.
! A DG element needs no reordering of the connectivity and no
! orientation. `FixOrientOfNptrs` leaves `nptrs` unchanged.
! `SetOrientation` ignores its arguments and sets every cell,
! face and edge orientation flag to 1.
!
! Use `HexahedronH1DGHierarchicalFEPointer` to allocate an object.
! The caller owns the allocation.
! To free it, call its `DEALLOCATE` binding, then the intrinsic
! `DEALLOCATE`.
!
! Examples
!
! - [test 1](|classes|HexahedronH1DGHierarchicalFE/examples/HexahedronH1DGHierarchicalFE_FixOrientOfNptrs_test_1.F90)
!
! See also: [[HexahedronH1HierarchicalFE_]], [[AbstractFE_]]
TYPE, EXTENDS(HexahedronH1HierarchicalFE_) :: HexahedronH1DGHierarchicalFE_
CONTAINS
  ! Methods overriding those of AbstractFE_
  !@Methods
  PROCEDURE, PUBLIC, PASS(obj) :: FixOrientOfNptrs => obj_FixOrientOfNptrs
  PROCEDURE, PUBLIC, PASS(obj) :: SetOrientation => obj_SetOrientation
  ! Deferred methods from AbstractFE_
  !@Methods
END TYPE HexahedronH1DGHierarchicalFE_

!----------------------------------------------------------------------------
!                                      HexahedronH1DGHierarchicalFEPointer_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-29
! summary: Nullable HexahedronH1DGHierarchicalFE pointer wrapper
!
! Wraps a pointer to a [[HexahedronH1DGHierarchicalFE_]] object. Use it
! to build arrays of pointers.
!
! The component `ptr` is a polymorphic pointer. It starts as `NULL()`.
! The wrapper does not own its target. Keep another reference to the
! target, so you can free it later.
!
! See also: [[HexahedronH1DGHierarchicalFE_]]
TYPE :: HexahedronH1DGHierarchicalFEPointer_
  CLASS(HexahedronH1DGHierarchicalFE_), POINTER :: ptr => NULL()
  !! Pointer to the finite element target; `NULL()` at start.
END TYPE HexahedronH1DGHierarchicalFEPointer_

!----------------------------------------------------------------------------
!                               HexahedronH1DGHierarchicalFEPointer@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-07-12
! summary: Allocate an uninitialized finite element target
!
! Allocates a new `HexahedronH1DGHierarchicalFE_` object and returns a
! pointer to it. The object is not initiated.
!
! The caller owns the allocation. When done, call the `DEALLOCATE`
! binding of the object. Then free it with the intrinsic `DEALLOCATE`.
!
! Returns:
!   ans : TYPE(HexahedronH1DGHierarchicalFE_) - pointer to the new object
!
! Examples
!
! - [test 1](|classes|HexahedronH1DGHierarchicalFE/examples/HexahedronH1DGHierarchicalFE_FixOrientOfNptrs_test_1.F90)
!
! See also: [[AbstractFE_]]

INTERFACE HexahedronH1DGHierarchicalFEPointer
  MODULE FUNCTION obj_HexahedronH1DGHierarchicalFEPointer1() RESULT(ans)
    TYPE(HexahedronH1DGHierarchicalFE_), POINTER :: ans
    !! Allocated finite element target returned to the caller.
  END FUNCTION obj_HexahedronH1DGHierarchicalFEPointer1
END INTERFACE HexahedronH1DGHierarchicalFEPointer

!----------------------------------------------------------------------------
!                                                  FixOrientOfNptrs@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-18
! summary: Do not reorder connectivity
!
! Leaves `nptrs` unchanged.
!
! A DG element needs no reordering of its connectivity. The type
! overrides this method, and the override does nothing.
!
! Examples
!
! - [test 1](|classes|HexahedronH1DGHierarchicalFE/examples/HexahedronH1DGHierarchicalFE_FixOrientOfNptrs_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_FixOrientOfNptrs(obj, nptrs, tsize)
    CLASS(HexahedronH1DGHierarchicalFE_), INTENT(INOUT) :: obj
    !! Finite element object of the declared class.
    INTEGER(I4B), INTENT(INOUT) :: nptrs(:)
    !! Node connectivity; the first tsize entries form the active buffer.
    INTEGER(I4B), INTENT(IN) :: tsize
    !! Number of active connectivity entries.
  END SUBROUTINE obj_FixOrientOfNptrs
END INTERFACE

!----------------------------------------------------------------------------
!                                                             SetOrientation
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-31
! summary: Sets unit orientation; a DG element needs none.
!
! Sets every cell, face and edge orientation flag of `obj` to 1.
! A DG element needs no orientation.
!
! The type overrides this method from [[HexahedronH1HierarchicalFE_]].
! The override ignores all its optional arguments.
!
! Examples
!
! - [test 1](|classes|HexahedronH1DGHierarchicalFE/examples/HexahedronH1DGHierarchicalFE_FixOrientOfNptrs_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_SetOrientation( &
    obj, cellOrient, faceOrient, edgeOrient, tCell, tFace, tEdge, errCheck)
    CLASS(HexahedronH1DGHierarchicalFE_), INTENT(INOUT) :: obj
    !! Finite element object of the declared class.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: cellOrient(:)
    !! Cell orientation; ignored.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: faceOrient(:, :)
    !! Face orientations; ignored.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: edgeOrient(:)
    !! Edge orientations; ignored.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: tCell
    !! Size of `cellOrient`; ignored.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: tFace
    !! Number of face columns; ignored.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: tEdge
    !! Size of `edgeOrient`; ignored.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: errCheck
    !! Error check flag; ignored.
  END SUBROUTINE obj_SetOrientation
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE HexahedronH1DGHierarchicalFE_Class
