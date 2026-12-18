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
! summary: Broken H1 spaces on line elements for Hierarchical poly.
!
! Defines the finite element type, its pointer wrapper and the procedures
! declared in this module. Implementations reside in the corresponding H1DGFE
! submodule.
!
MODULE LineH1DGHierarchicalFE_Class
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE LineH1HierarchicalFE_Class, ONLY: LineH1HierarchicalFE_
IMPLICIT NONE
PRIVATE

PUBLIC :: LineH1DGHierarchicalFE_
PUBLIC :: LineH1DGHierarchicalFEPointer_
PUBLIC :: LineH1DGHierarchicalFEPointer

!----------------------------------------------------------------------------
!                                                   LineH1DGHierarchicalFE_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-29
! summary: Broken H1 space on a line element, hierarchical basis
!
! Finite element for a broken H1 (discontinuous Galerkin) space on a line.
! It extends [[LineH1HierarchicalFE_]] and uses the hierarchical basis.
!
! The type adds no data components. It overrides two bindings.
! A broken space needs no orientation, so both bindings ignore the
! orientation of the element.
!
! Examples
!
! - [test 1](|classes|LineH1DGLagrangeFE/examples/FixOrientOfNptrs_test_1.F90)
!
! See also: [[LineH1HierarchicalFE_]]

TYPE, EXTENDS(LineH1HierarchicalFE_) :: LineH1DGHierarchicalFE_
CONTAINS
  PROCEDURE, PUBLIC, PASS(obj) :: FixOrientOfNptrs => obj_FixOrientOfNptrs
  !! Does nothing; keeps the connectivity.
  PROCEDURE, PUBLIC, PASS(obj) :: SetOrientation => obj_SetOrientation
  !! Sets unit orientation.
END TYPE LineH1DGHierarchicalFE_

!----------------------------------------------------------------------------
!                                             LineH1DGHierarchicalFEPointer_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-31
! summary: Nullable LineH1DGHierarchicalFE pointer wrapper
!
! Wraps a pointer to a [[LineH1DGHierarchicalFE_]] object.
! Use it to build arrays of pointers.
! The component `ptr` is null by default.
!
! @note
! The wrapper does not own its target.
! Keep another reference to the target if you must deallocate it later.
! @endnote
TYPE :: LineH1DGHierarchicalFEPointer_
  CLASS(LineH1DGHierarchicalFE_), POINTER :: ptr => NULL()
  !! Pointer to the finite element object
END TYPE LineH1DGHierarchicalFEPointer_

!----------------------------------------------------------------------------
!                                       LineH1DGHierarchicalFEPointer@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-31
! summary: Allocate an uninitialized finite element target
!
! Returns a pointer to a new `LineH1DGHierarchicalFE_` object.
! The object is not initialized.
!
! The caller owns the pointer. When finished, follow these steps.
!
! 1. Call the `DEALLOCATE` binding of the object.
! 2. Release the pointer with the intrinsic `DEALLOCATE`.
!
! Returns:
! ans : TYPE(LineH1DGHierarchicalFE_), POINTER - the new, uninitialized
! object
!
! Examples
!
! - [test 1](|classes|LineH1DGLagrangeFE/examples/FixOrientOfNptrs_test_1.F90)
! - [test 2](|classes|LineH1DGHierarchicalFE/examples/LineH1DGHierarchicalFE_FixOrientOfNptrs_test_1.F90)

INTERFACE LineH1DGHierarchicalFEPointer
  MODULE FUNCTION obj_LineH1DGHierarchicalFEPointer1() RESULT(ans)
    TYPE(LineH1DGHierarchicalFE_), POINTER :: ans
    !! new, uninitialized finite element object
  END FUNCTION obj_LineH1DGHierarchicalFEPointer1
END INTERFACE LineH1DGHierarchicalFEPointer

!----------------------------------------------------------------------------
!                                                  FixOrientOfNptrs@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-18
! summary: Does nothing; DG does not reorder connectivity
!
! Leaves `nptrs` unchanged.
! A broken H1 space needs no reordering of the node numbers.
!
! Examples
!
! - [test 1](|classes|LineH1DGLagrangeFE/examples/FixOrientOfNptrs_test_1.F90)
! - [test 2](|classes|LineH1DGHierarchicalFE/examples/LineH1DGHierarchicalFE_FixOrientOfNptrs_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_FixOrientOfNptrs(obj, nptrs, tsize)
    CLASS(LineH1DGHierarchicalFE_), INTENT(INOUT) :: obj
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
! summary: Sets unit orientation; DG needs no orientation
!
! Sets the cell, face and edge orientations of `obj` to one.
! A broken H1 space does not use orientation.
! This routine replaces `SetOrientation` of [[LineH1FE_]].
!
! @note
! The orientation arguments are ignored.
! @endnote
!
! Examples
!
! - [test 1](|classes|LineH1DGLagrangeFE/examples/FixOrientOfNptrs_test_1.F90)
! - [test 2](|classes|LineH1DGHierarchicalFE/examples/LineH1DGHierarchicalFE_FixOrientOfNptrs_test_1.F90)
!
! See also: [[LineH1FE_:SetOrientation]]

INTERFACE
  MODULE SUBROUTINE obj_SetOrientation( &
    obj, cellOrient, faceOrient, edgeOrient, tCell, tFace, tEdge, errCheck)
    CLASS(LineH1DGHierarchicalFE_), INTENT(INOUT) :: obj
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

END MODULE LineH1DGHierarchicalFE_Class
