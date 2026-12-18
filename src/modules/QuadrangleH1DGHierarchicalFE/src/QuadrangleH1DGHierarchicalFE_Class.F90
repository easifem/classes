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
! summary: QuadrangleH1DGHierarchicalFE public interfaces
!
! Defines the finite element type, its pointer wrapper and the procedures
! declared in this module. Implementations reside in the corresponding
! submodule.
!
MODULE QuadrangleH1DGHierarchicalFE_Class
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: LGT
USE QuadrangleH1HierarchicalFE_Class, ONLY: QuadrangleH1HierarchicalFE_
IMPLICIT NONE
PRIVATE

PUBLIC :: QuadrangleH1DGHierarchicalFE_
PUBLIC :: QuadrangleH1DGHierarchicalFEPointer_
PUBLIC :: QuadrangleH1DGHierarchicalFEPointer

!----------------------------------------------------------------------------
!                                               QuadrangleH1DGHierarchicalFE_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-29
! summary: Discontinuous hierarchical H1 finite element on a quadrangle
!
! Describes a discontinuous Galerkin (DG) element on a quadrangle. It
! uses hierarchical polynomials.
!
! The type extends `QuadrangleH1HierarchicalFE_` and adds no components.
! It inherits the state and the basis options of its parent.
!
! The type overrides two methods, because a DG element needs no
! orientation and no reordering of its connectivity.
!
! 1. `FixOrientOfNptrs` leaves the connectivity unchanged.
! 2. `SetOrientation` sets every orientation to one.
!
! The function `QuadrangleH1DGHierarchicalFEPointer` returns a new
! target. The caller owns it. To free it, call the `DEALLOCATE` binding
! first, then the intrinsic `DEALLOCATE`.
!
TYPE, EXTENDS(QuadrangleH1HierarchicalFE_) :: QuadrangleH1DGHierarchicalFE_
CONTAINS
  ! Overridden methods from QuadrangleH1FE_
  !@Methods
  PROCEDURE, PUBLIC, PASS(obj) :: FixOrientOfNptrs => obj_FixOrientOfNptrs
  !! Leaves the connectivity unchanged.
  PROCEDURE, PUBLIC, PASS(obj) :: SetOrientation => obj_SetOrientation
  !! Sets unit orientation for all cell, face and edge data.
END TYPE QuadrangleH1DGHierarchicalFE_

!----------------------------------------------------------------------------
!                                       QuadrangleH1DGHierarchicalFEPointer_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-29
! summary: Pointer wrapper for QuadrangleH1DGHierarchicalFE_
!
! Holds one pointer to a `QuadrangleH1DGHierarchicalFE_` object. This lets
! you build arrays of such pointers.
!
! The component `ptr` is a polymorphic pointer. It is null by default.
! The wrapper does not own its target. Keep another reference to the target
! if you need to deallocate it later.
!
TYPE :: QuadrangleH1DGHierarchicalFEPointer_
  CLASS(QuadrangleH1DGHierarchicalFE_), POINTER :: ptr => NULL()
END TYPE QuadrangleH1DGHierarchicalFEPointer_

!----------------------------------------------------------------------------
!                                QuadrangleH1DGHierarchicalFEPointer@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-07-12
! summary: Allocates an uninitialized finite element and returns a pointer
!
! Allocates a new `QuadrangleH1DGHierarchicalFE_` target and returns a
! pointer to it. It does not call `Initiate`.
!
! The caller owns the target. When finished, call the `DEALLOCATE`
! binding of the target, then use the intrinsic `DEALLOCATE` on the
! pointer.
!
! Returns:
!   ans : `TYPE(QuadrangleH1DGHierarchicalFE_), POINTER` - the new target
!
! Examples
!
! - [test 2](|classes|QuadrangleH1DGHierarchicalFE/examples/FixOrientOfNptrs_test_2.F90)
!
! See also: [[AbstractFE_]]

INTERFACE QuadrangleH1DGHierarchicalFEPointer
  MODULE FUNCTION obj_QuadrangleH1DGHierarchicalFEPointer1() RESULT(ans)
    TYPE(QuadrangleH1DGHierarchicalFE_), POINTER :: ans
    !! Allocated finite element target returned to the caller.
  END FUNCTION obj_QuadrangleH1DGHierarchicalFEPointer1
END INTERFACE QuadrangleH1DGHierarchicalFEPointer

!----------------------------------------------------------------------------
!                                                  FixOrientOfNptrs@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-18
! summary: Leaves the connectivity unchanged
!
! Does nothing. Discontinuous Galerkin elements need no reordering of
! the connectivity, so this routine replaces the one of
! [[QuadrangleH1FE_]].
!
! Examples
!
! - [test 2](|classes|QuadrangleH1DGHierarchicalFE/examples/FixOrientOfNptrs_test_2.F90)
!
! See also: [[QuadrangleH1FE_]]

INTERFACE
  MODULE SUBROUTINE obj_FixOrientOfNptrs(obj, nptrs, tsize)
    CLASS(QuadrangleH1DGHierarchicalFE_), INTENT(INOUT) :: obj
    !! Finite element object of the declared class.
    INTEGER(I4B), INTENT(INOUT) :: nptrs(:)
    !! Node connectivity; it is not changed.
    INTEGER(I4B), INTENT(IN) :: tsize
    !! Number of entries of `nptrs` in use; ignored.
  END SUBROUTINE obj_FixOrientOfNptrs
END INTERFACE

!----------------------------------------------------------------------------
!                                                     SetOrientation@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-31
! summary: Sets unit orientation for all cell, face and edge data
!
! Sets the cell, face and edge orientations of `obj%opt` to one.
! Discontinuous Galerkin elements need no orientation, so this routine
! replaces the one of [[QuadrangleH1FE_]].
!
! This routine ignores all its arguments. They match the interface of
! [[QuadrangleH1FE_]].
!
! Examples
!
! - [test 1](|classes|QuadrangleH1DGHierarchicalFE/examples/SetOrientation_test_1.F90)
!
! See also: [[QuadrangleH1FE_]]

INTERFACE
  MODULE SUBROUTINE obj_SetOrientation( &
    obj, cellOrient, faceOrient, edgeOrient, tCell, tFace, tEdge, errCheck)
    CLASS(QuadrangleH1DGHierarchicalFE_), INTENT(INOUT) :: obj
    !! Finite element object of the declared class.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: cellOrient(:)
    !! Cell orientation; ignored.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: faceOrient(:, :)
    !! Face orientation; ignored.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: edgeOrient(:)
    !! Edge orientation; ignored.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: tCell
    !! Size of `cellOrient`; ignored.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: tFace
    !! Number of columns of `faceOrient`; ignored.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: tEdge
    !! Size of `edgeOrient`; ignored.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: errCheck
    !! Error check flag; ignored.
  END SUBROUTINE obj_SetOrientation
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE QuadrangleH1DGHierarchicalFE_Class
