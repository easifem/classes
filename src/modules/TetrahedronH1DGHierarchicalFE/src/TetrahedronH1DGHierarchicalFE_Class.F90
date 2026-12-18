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
! summary: TetrahedronH1DGHierarchicalFE public interfaces
!
! Defines the finite element type, its pointer wrapper and the procedures
! declared in this module. Implementations reside in the corresponding H1DGFE
! submodule.
!
MODULE TetrahedronH1DGHierarchicalFE_Class
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: LGT
USE TetrahedronH1HierarchicalFE_Class, ONLY: TetrahedronH1HierarchicalFE_
IMPLICIT NONE
PRIVATE

PUBLIC :: TetrahedronH1DGHierarchicalFE_
PUBLIC :: TetrahedronH1DGHierarchicalFEPointer_
PUBLIC :: TetrahedronH1DGHierarchicalFEPointer

!----------------------------------------------------------------------------
!                                              TetrahedronH1DGHierarchicalFE_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-29
! summary: TetrahedronH1DGHierarchicalFE finite element interfaces
!
! Discontinuous Galerkin (DG) H1 hierarchical finite element on a
! tetrahedron. It extends `TetrahedronH1HierarchicalFE_` and adds no data
! components.
!
! A DG element shares no degrees of freedom with its neighbours.
! It needs no reordering of the connectivity and no orientation data.
! The type overrides two bindings of its parent:
!
! 1. `FixOrientOfNptrs` does nothing.
! 2. `SetOrientation` sets every orientation flag to 1.
!
! @note
! The parent type `TetrahedronH1HierarchicalFE_` has placeholder versions
! of `SetOrder`, `GetLocalElemShapeData` and `GetGlobalElemShapeData`.
! This type inherits them, so they are not implemented yet.
! @endnote
!
! Changes:
!
! - 2026-12-18: the two bindings are declared; before, the
!   parent methods ran and reordered the connectivity.
TYPE, EXTENDS(TetrahedronH1HierarchicalFE_) :: TetrahedronH1DGHierarchicalFE_
CONTAINS
  ! Methods overriding those of TetrahedronH1FE_
  !@Methods
  PROCEDURE, PUBLIC, PASS(obj) :: FixOrientOfNptrs => obj_FixOrientOfNptrs
  !! Does nothing: the connectivity is not reordered.
  PROCEDURE, PUBLIC, PASS(obj) :: SetOrientation => obj_SetOrientation
  !! Sets all orientation data to one.
END TYPE TetrahedronH1DGHierarchicalFE_

!----------------------------------------------------------------------------
!                                      TetrahedronH1DGHierarchicalFEPointer_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-29
! summary: Nullable TetrahedronH1DGHierarchicalFE pointer wrapper
!
! Holds a pointer to a `TetrahedronH1DGHierarchicalFE_`. It is useful for
! arrays of pointers.
! The wrapper does not own its target. Keep another reference to the
! target if you must deallocate it.
!
TYPE :: TetrahedronH1DGHierarchicalFEPointer_
  CLASS(TetrahedronH1DGHierarchicalFE_), POINTER :: ptr => NULL()
  !! pointer to the element; null by default
END TYPE TetrahedronH1DGHierarchicalFEPointer_

!----------------------------------------------------------------------------
!                               TetrahedronH1DGHierarchicalFEPointer@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-07-12
! summary: Allocates an uninitialized finite element target
!
! Returns a pointer to a new `TetrahedronH1DGHierarchicalFE_`.
! It does not call `Initiate`, so the element is empty.
! The caller owns the target.
! When finished, call its `DEALLOCATE` binding.
! Then free the target with the intrinsic `DEALLOCATE`.
!
! Returns:
!   ans : TYPE(TetrahedronH1DGHierarchicalFE_), POINTER - new empty element
!
! Examples
!
! - [test 1](|classes|TetrahedronH1DGHierarchicalFE/examples/TetrahedronH1DGHierarchicalFE_FixOrientOfNptrs_test_1.F90)
!
! See also: [[AbstractFE_]]

INTERFACE TetrahedronH1DGHierarchicalFEPointer
  MODULE FUNCTION obj_TetrahedronH1DGHierarchicalFEPointer1() RESULT(ans)
    TYPE(TetrahedronH1DGHierarchicalFE_), POINTER :: ans
    !! new empty element; the caller must deallocate it
  END FUNCTION obj_TetrahedronH1DGHierarchicalFEPointer1
END INTERFACE TetrahedronH1DGHierarchicalFEPointer

!----------------------------------------------------------------------------
!                                                  FixOrientOfNptrs@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-18
! summary: Does nothing; a DG element needs no connectivity reordering
!
! This routine leaves `nptrs` unchanged.
! A DG element does not share degrees of freedom with its neighbours.
! This routine replaces the version of [[TetrahedronH1FE_]].
!
! Examples
!
! - [test 1](|classes|TetrahedronH1DGHierarchicalFE/examples/TetrahedronH1DGHierarchicalFE_FixOrientOfNptrs_test_1.F90)
!
! See also: [[TetrahedronH1FE_]]

INTERFACE
  MODULE SUBROUTINE obj_FixOrientOfNptrs(obj, nptrs, tsize)
    CLASS(TetrahedronH1DGHierarchicalFE_), INTENT(INOUT) :: obj
    !! Finite element object of the declared class.
    INTEGER(I4B), INTENT(INOUT) :: nptrs(:)
    !! Node connectivity. Not changed.
    INTEGER(I4B), INTENT(IN) :: tsize
    !! Number of entries in `nptrs`. Not used.
  END SUBROUTINE obj_FixOrientOfNptrs
END INTERFACE

!----------------------------------------------------------------------------
!                                                             SetOrientation
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-31
! summary: Sets unit orientation for a DG element
!
! Sets every cell, face and edge orientation flag of the element to 1.
! A DG element needs no orientation data.
! This routine replaces the version of [[TetrahedronH1FE_]].
!
! @note
! The routine ignores all its optional arguments. They exist only to
! match the parent interface.
! @endnote
!
! Examples
!
! - [test 1](|classes|TetrahedronH1DGHierarchicalFE/examples/TetrahedronH1DGHierarchicalFE_FixOrientOfNptrs_test_1.F90)
!
! See also: [[TetrahedronH1FE_]]

INTERFACE
  MODULE SUBROUTINE obj_SetOrientation( &
    obj, cellOrient, faceOrient, edgeOrient, tCell, tFace, tEdge, errCheck)
    CLASS(TetrahedronH1DGHierarchicalFE_), INTENT(INOUT) :: obj
    !! Finite element object of the declared class.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: cellOrient(:)
    !! Cell orientation data. Not used.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: faceOrient(:, :)
    !! Face orientation data, three rows per face. Not used.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: edgeOrient(:)
    !! Edge orientation data. Not used.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: tCell
    !! Size of the cell data. Not used.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: tFace
    !! Number of face columns. Not used.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: tEdge
    !! Size of the edge data. Not used.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: errCheck
    !! Error check flag. Not used.
  END SUBROUTINE obj_SetOrientation
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE TetrahedronH1DGHierarchicalFE_Class
