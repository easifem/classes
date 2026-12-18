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
! summary: PyramidH1DGHierarchicalFE public interfaces
!
! Defines the finite element type, its pointer wrapper and the procedures
! declared in this module. Implementations reside in the corresponding H1DGFE
! submodule.
!
MODULE PyramidH1DGHierarchicalFE_Class
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: LGT
USE PyramidH1HierarchicalFE_Class, ONLY: PyramidH1HierarchicalFE_
IMPLICIT NONE
PRIVATE

PUBLIC :: PyramidH1DGHierarchicalFE_
PUBLIC :: PyramidH1DGHierarchicalFEPointer_
PUBLIC :: PyramidH1DGHierarchicalFEPointer

!----------------------------------------------------------------------------
!                                              PyramidH1DGHierarchicalFE_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-29
! summary: Discontinuous Galerkin hierarchical H1 finite element on a pyramid
!
! This type extends `PyramidH1HierarchicalFE_`. It adds no data components.
! It uses the data and the methods of the parent type.
!
! The type overrides two bindings, because a discontinuous Galerkin
! element needs no connectivity reordering and no orientation:
!
! - `FixOrientOfNptrs` leaves the connectivity unchanged.
! - `SetOrientation` sets every orientation to one.
!
! Use [[PyramidH1DGHierarchicalFEPointer]] to allocate an element.
!
TYPE, EXTENDS(PyramidH1HierarchicalFE_) :: PyramidH1DGHierarchicalFE_

CONTAINS
  ! Methods overriding those of AbstractFE_
  !@Methods
  PROCEDURE, PUBLIC, PASS(obj) :: FixOrientOfNptrs => obj_FixOrientOfNptrs
  PROCEDURE, PUBLIC, PASS(obj) :: SetOrientation => obj_SetOrientation
  ! Deferred methods from AbstractFE_
  !@Methods

END TYPE PyramidH1DGHierarchicalFE_

!----------------------------------------------------------------------------
!                                      PyramidH1DGHierarchicalFEPointer_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-29
! summary: Nullable PyramidH1DGHierarchicalFE pointer wrapper
!
! This type holds one pointer to a `PyramidH1DGHierarchicalFE_` element.
! Use it to build arrays of element pointers.
!
! - `ptr` points to the element. It is null at the start.
! - The wrapper does not own the target. The caller must free the target
!   with `DEALLOCATE`.
!
TYPE :: PyramidH1DGHierarchicalFEPointer_
  CLASS(PyramidH1DGHierarchicalFE_), POINTER :: ptr => NULL()
END TYPE PyramidH1DGHierarchicalFEPointer_

!----------------------------------------------------------------------------
!                               PyramidH1DGHierarchicalFEPointer@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-07-12
! summary: Allocate an uninitialized finite element target
!
! Allocates a new `PyramidH1DGHierarchicalFE_` element and returns a
! pointer to it. The element is not initiated.
!
! The caller owns the element. When finished, call the `DEALLOCATE`
! binding of the element, then the intrinsic `DEALLOCATE` on the pointer.
!
! Returns:
!   ans : TYPE(PyramidH1DGHierarchicalFE_) - pointer to the new element
!
! Examples
!
! - [test 1](|classes|PyramidH1DGHierarchicalFE/examples/PyramidH1DGHierarchicalFE_FixOrientOfNptrs_test_1.F90)
!
! See also: [[AbstractFE_]]

INTERFACE PyramidH1DGHierarchicalFEPointer
  MODULE FUNCTION obj_PyramidH1DGHierarchicalFEPointer1() RESULT(ans)
    TYPE(PyramidH1DGHierarchicalFE_), POINTER :: ans
    !! Allocated finite element target returned to the caller.
  END FUNCTION obj_PyramidH1DGHierarchicalFEPointer1
END INTERFACE PyramidH1DGHierarchicalFEPointer

!----------------------------------------------------------------------------
!                                                  FixOrientOfNptrs@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-18
! summary: Keep the connectivity unchanged
!
! This routine does nothing. It leaves `nptrs` unchanged.
! A discontinuous Galerkin element needs no reordering of its nodes.
! The routine overrides the method of the parent type.
!
! Examples
!
! - [test 1](|classes|PyramidH1DGHierarchicalFE/examples/PyramidH1DGHierarchicalFE_FixOrientOfNptrs_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_FixOrientOfNptrs(obj, nptrs, tsize)
    CLASS(PyramidH1DGHierarchicalFE_), INTENT(INOUT) :: obj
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
! summary: Set all orientations of the element to one
!
! This routine sets the cell, face and edge orientations of `obj` to one.
! A discontinuous Galerkin element needs no orientation.
! The routine overrides the method of the parent type.
!
! @note
! All arguments are ignored. The orientations are always set to one.
! @endnote
!
! Examples
!
! - [test 1](|classes|PyramidH1DGHierarchicalFE/examples/PyramidH1DGHierarchicalFE_FixOrientOfNptrs_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_SetOrientation( &
    obj, cellOrient, faceOrient, edgeOrient, tCell, tFace, tEdge, errCheck)
    CLASS(PyramidH1DGHierarchicalFE_), INTENT(INOUT) :: obj
    !! Finite element object of the declared class.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: cellOrient(:)
    !! Cell orientation data; conventions depend on element topology.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: faceOrient(:, :)
    !! Facet orientations, normally three rows per facet.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: edgeOrient(:)
    !! Edge orientation data.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: tCell
    !! Active size of cell order or orientation data.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: tFace
    !! Active number of face columns.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: tEdge
    !! Active size of edge data.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: errCheck
    !! Optional DEBUG validation control forwarded where supported.
  END SUBROUTINE obj_SetOrientation
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE PyramidH1DGHierarchicalFE_Class
