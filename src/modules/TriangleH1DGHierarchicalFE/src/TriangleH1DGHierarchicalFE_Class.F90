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
! summary: TriangleH1DGHierarchicalFE public interfaces
!
! Defines the finite element type, its pointer wrapper and the procedures
! declared in this module. Implementations reside in the corresponding H1DGFE
! submodule.
!
MODULE TriangleH1DGHierarchicalFE_Class
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: ElemShapeData_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: LGT
USE TriangleH1HierarchicalFE_Class, ONLY: TriangleH1HierarchicalFE_
IMPLICIT NONE
PRIVATE

PUBLIC :: TriangleH1DGHierarchicalFE_
PUBLIC :: TriangleH1DGHierarchicalFEPointer_
PUBLIC :: TriangleH1DGHierarchicalFEPointer

!----------------------------------------------------------------------------
!                                                TriangleH1DGHierarchicalFE_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-29
! summary: Broken H1 element on a triangle with hierarchical polynomials
!
! Describes a discontinuous Galerkin (DG) element on a triangle. It uses
! hierarchical polynomials.
!
! The type extends [[TriangleH1HierarchicalFE_]] and adds no components.
! It inherits most methods from that type. It overrides the two
! orientation methods, because a DG space needs no orientation.
!
! 1. `FixOrientOfNptrs` leaves the connectivity unchanged.
! 2. `SetOrientation` sets every orientation to 1.
!
! The function `TriangleH1DGHierarchicalFEPointer` returns a new target.
! The caller owns it.
!
TYPE, EXTENDS(TriangleH1HierarchicalFE_) :: TriangleH1DGHierarchicalFE_
CONTAINS
  ! Methods overriding those of TriangleH1FE_
  !@Methods
  PROCEDURE, PUBLIC, PASS(obj) :: FixOrientOfNptrs => obj_FixOrientOfNptrs
  !! Does nothing; DG needs no reordering of the connectivity.
  PROCEDURE, PUBLIC, PASS(obj) :: SetOrientation => obj_SetOrientation
  !! Sets all orientations to 1; DG needs no orientation.
  ! Deferred methods from AbstractFE_
  !@Methods
END TYPE TriangleH1DGHierarchicalFE_

!----------------------------------------------------------------------------
!                                         TriangleH1DGHierarchicalFEPointer_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-31
! summary: Pointer wrapper for `TriangleH1DGHierarchicalFE_`
!
! Holds one pointer to a `TriangleH1DGHierarchicalFE_` object. Use it to
! build arrays of element pointers.
!
! The wrapper does not own its target. Keep another reference to the
! target, so that you can deallocate it later.
!
! The component `ptr` is null at start.
!
TYPE :: TriangleH1DGHierarchicalFEPointer_
  CLASS(TriangleH1DGHierarchicalFE_), POINTER :: ptr => NULL()
  !! Pointer to the element; null at start
END TYPE TriangleH1DGHierarchicalFEPointer_

!----------------------------------------------------------------------------
!                                  TriangleH1DGHierarchicalFEPointer@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-31
! summary: Allocate an uninitialized finite element target
!
! Allocates a new `TriangleH1DGHierarchicalFE_` object and returns a
! pointer to it. The object is not initiated.
!
! The caller owns the object. When finished, call its `DEALLOCATE`
! binding to reset it. Then free it with the intrinsic `DEALLOCATE`.
!
! Returns:
!   ans : `TYPE(TriangleH1DGHierarchicalFE_), POINTER` - new object
!
! Examples
!
! - [test 2](|classes|TriangleH1DGHierarchicalFE/examples/FixOrientOfNptrs_test_2.F90)
!
! See also: [[AbstractFE_]]

INTERFACE TriangleH1DGHierarchicalFEPointer
  MODULE FUNCTION obj_TriangleH1DGHierarchicalFEPointer1() RESULT(ans)
    TYPE(TriangleH1DGHierarchicalFE_), POINTER :: ans
    !! Allocated finite element target returned to the caller.
  END FUNCTION obj_TriangleH1DGHierarchicalFEPointer1
END INTERFACE TriangleH1DGHierarchicalFEPointer

!----------------------------------------------------------------------------
!                                                  FixOrientOfNptrs@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-18
! summary: Does nothing, because DG needs no reordering
!
! Leaves `nptrs` unchanged. A broken (DG) space has no shared degrees
! of freedom between elements, so the connectivity needs no reordering.
!
! This routine overrides the method of [[TriangleH1FE_]].
!
! Examples
!
! - [test 2](|classes|TriangleH1DGHierarchicalFE/examples/FixOrientOfNptrs_test_2.F90)
!
! See also: [[TriangleH1DGHierarchicalFE_:SetOrientation]]

INTERFACE
  MODULE SUBROUTINE obj_FixOrientOfNptrs(obj, nptrs, tsize)
    CLASS(TriangleH1DGHierarchicalFE_), INTENT(INOUT) :: obj
    !! Finite element object of the declared class.
    INTEGER(I4B), INTENT(INOUT) :: nptrs(:)
    !! Node connectivity; it is not changed.
    INTEGER(I4B), INTENT(IN) :: tsize
    !! Number of entries of `nptrs` in use.
  END SUBROUTINE obj_FixOrientOfNptrs
END INTERFACE

!----------------------------------------------------------------------------
!                                                             SetOrientation
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-31
! summary: Sets all orientations to 1, because DG needs no orientation
!
! Sets the cell, face and edge orientations of the element to 1.
! A broken (DG) space has no shared degrees of freedom between
! elements, so orientation does not matter.
!
! All arguments are optional and ignored. The routine does not read
! them, so it never checks them either.
!
! This routine overrides the method of [[TriangleH1FE_]].
!
! Examples
!
! - [test 1](|classes|TriangleH1DGHierarchicalFE/examples/SetOrientation_test_1.F90)
!
! See also: [[TriangleH1DGHierarchicalFE_:FixOrientOfNptrs]]

INTERFACE
  MODULE SUBROUTINE obj_SetOrientation( &
    obj, cellOrient, faceOrient, edgeOrient, tCell, tFace, tEdge, errCheck)
    CLASS(TriangleH1DGHierarchicalFE_), INTENT(INOUT) :: obj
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

END MODULE TriangleH1DGHierarchicalFE_Class
