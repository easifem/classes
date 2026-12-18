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
! summary: PrismH1DGHierarchicalFE public interfaces
!
! Defines the finite element type, its pointer wrapper and the procedures
! declared in this module. Implementations reside in the corresponding H1DGFE
! submodule.
!
MODULE PrismH1DGHierarchicalFE_Class
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: LGT
USE PrismH1HierarchicalFE_Class, ONLY: PrismH1HierarchicalFE_
IMPLICIT NONE
PRIVATE

PUBLIC :: PrismH1DGHierarchicalFE_
PUBLIC :: PrismH1DGHierarchicalFEPointer_
PUBLIC :: PrismH1DGHierarchicalFEPointer

!----------------------------------------------------------------------------
!                                              PrismH1DGHierarchicalFE_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-29
! summary: Discontinuous Galerkin hierarchical element on a prism
!
! `PrismH1DGHierarchicalFE_` extends `PrismH1HierarchicalFE_`. It adds no
! data components. It uses the same hierarchical basis as its parent.
!
! A discontinuous Galerkin (DG) element needs no node reordering and no
! orientation. The type therefore overrides two bindings:
!
! - `FixOrientOfNptrs` leaves the connectivity as it is.
! - `SetOrientation` sets a unit orientation.
!
! The pointer function `PrismH1DGHierarchicalFEPointer` allocates an
! empty object. The caller owns it. To free it, call its `DEALLOCATE`
! binding and then the intrinsic `DEALLOCATE`.
!
TYPE, EXTENDS(PrismH1HierarchicalFE_) :: PrismH1DGHierarchicalFE_

CONTAINS
  ! Methods overriding those of AbstractFE_
  !@Methods
  PROCEDURE, PUBLIC, PASS(obj) :: FixOrientOfNptrs => obj_FixOrientOfNptrs
  PROCEDURE, PUBLIC, PASS(obj) :: SetOrientation => obj_SetOrientation
  ! Deferred methods from AbstractFE_
  !@Methods

END TYPE PrismH1DGHierarchicalFE_

!----------------------------------------------------------------------------
!                                      PrismH1DGHierarchicalFEPointer_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-29
! summary: Pointer wrapper for `PrismH1DGHierarchicalFE_`
!
! The wrapper holds one polymorphic pointer to a
! `PrismH1DGHierarchicalFE_` object. The pointer is null at first. Use
! the wrapper to build arrays of pointers.
!
! The wrapper does not own its target. The caller must keep an owning
! reference and free the target.
!
TYPE :: PrismH1DGHierarchicalFEPointer_
  CLASS(PrismH1DGHierarchicalFE_), POINTER :: ptr => NULL()
  !! Pointer to the element object. It is null at first.
END TYPE PrismH1DGHierarchicalFEPointer_

!----------------------------------------------------------------------------
!                               PrismH1DGHierarchicalFEPointer@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-07-12
! summary: Allocate an empty element and return a pointer to it
!
! This function allocates a new `PrismH1DGHierarchicalFE_` object. It
! does not initiate the object.
!
! The caller owns the allocation. To free it, call the `DEALLOCATE`
! binding of the object, then the intrinsic `DEALLOCATE` on the pointer.
!
! Returns:
! ans : TYPE(PrismH1DGHierarchicalFE_) - pointer to the new element
!
! Examples
!
! - [test 1](|classes|PrismH1DGHierarchicalFE/examples/PrismH1DGHierarchicalFE_FixOrientOfNptrs_test_1.F90)
!
! See also: [[AbstractFE_]]

INTERFACE PrismH1DGHierarchicalFEPointer
  MODULE FUNCTION obj_PrismH1DGHierarchicalFEPointer1() RESULT(ans)
    TYPE(PrismH1DGHierarchicalFE_), POINTER :: ans
    !! Pointer to the new element.
  END FUNCTION obj_PrismH1DGHierarchicalFEPointer1
END INTERFACE PrismH1DGHierarchicalFEPointer

!----------------------------------------------------------------------------
!                                                  FixOrientOfNptrs@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-18
! summary: Leave the connectivity as it is
!
! A DG element needs no node reordering. This routine overrides the
! parent method and does nothing. It leaves `nptrs` unchanged.
!
! Examples
!
! - [test 1](|classes|PrismH1DGHierarchicalFE/examples/PrismH1DGHierarchicalFE_FixOrientOfNptrs_test_1.F90)
!
! See also: [[PrismH1HierarchicalFE_]]

INTERFACE
  MODULE SUBROUTINE obj_FixOrientOfNptrs(obj, nptrs, tsize)
    CLASS(PrismH1DGHierarchicalFE_), INTENT(INOUT) :: obj
    !! DG hierarchical prism element.
    INTEGER(I4B), INTENT(INOUT) :: nptrs(:)
    !! Node numbers of the element. Not changed.
    INTEGER(I4B), INTENT(IN) :: tsize
    !! Number of entries of `nptrs` in use. Not used.
  END SUBROUTINE obj_FixOrientOfNptrs
END INTERFACE

!----------------------------------------------------------------------------
!                                                             SetOrientation
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-31
! summary: Set unit orientation, as DG needs no orientation
!
! A DG element needs no orientation. This routine overrides the method
! of the parent type.
!
! It sets every cell, face and edge orientation of the element to 1.
! It ignores all arguments except `obj`.
!
! Examples
!
! - [test 1](|classes|PrismH1DGHierarchicalFE/examples/PrismH1DGHierarchicalFE_FixOrientOfNptrs_test_1.F90)
!
! See also: [[PrismH1HierarchicalFE_]]

INTERFACE
  MODULE SUBROUTINE obj_SetOrientation( &
    obj, cellOrient, faceOrient, edgeOrient, tCell, tFace, tEdge, errCheck)
    CLASS(PrismH1DGHierarchicalFE_), INTENT(INOUT) :: obj
    !! DG hierarchical prism element. Its orientation is set to 1.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: cellOrient(:)
    !! Not used.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: faceOrient(:, :)
    !! Not used.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: edgeOrient(:)
    !! Not used.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: tCell
    !! Not used.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: tFace
    !! Not used.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: tEdge
    !! Not used.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: errCheck
    !! Not used.
  END SUBROUTINE obj_SetOrientation
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE PrismH1DGHierarchicalFE_Class
