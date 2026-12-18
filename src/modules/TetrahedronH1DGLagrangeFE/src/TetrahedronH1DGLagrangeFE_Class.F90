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
! summary: TetrahedronH1DGLagrangeFE public interfaces
!
! Defines the finite element type, its pointer wrapper and the procedures
! declared in this module. Implementations reside in the corresponding H1DGFE
! submodule.
!
MODULE TetrahedronH1DGLagrangeFE_Class
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: LGT
USE TetrahedronH1LagrangeFE_Class, ONLY: TetrahedronH1LagrangeFE_
IMPLICIT NONE
PRIVATE

PUBLIC :: TetrahedronH1DGLagrangeFE_
PUBLIC :: TetrahedronH1DGLagrangeFEPointer_
PUBLIC :: TetrahedronH1DGLagrangeFEPointer

!----------------------------------------------------------------------------
!                                              TetrahedronH1DGLagrangeFE_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-29
! summary: TetrahedronH1DGLagrangeFE finite element interfaces
!
! Discontinuous Galerkin (DG) H1 Lagrange finite element on a tetrahedron.
! It extends `TetrahedronH1LagrangeFE_` and adds no data components.
!
! A DG element shares no degrees of freedom with its neighbours.
! It needs no reordering of the connectivity and no orientation data.
! The type therefore overrides two bindings of its parent:
!
! 1. `FixOrientOfNptrs` does nothing.
! 2. `SetOrientation` sets every orientation flag to 1.
!
! Changes:
!
! - 2026-12-18: the two bindings are declared; before, the
!   parent methods ran and reordered the connectivity.
TYPE, EXTENDS(TetrahedronH1LagrangeFE_) :: TetrahedronH1DGLagrangeFE_
CONTAINS
  ! Methods overriding those of TetrahedronH1FE_
  !@Methods
  PROCEDURE, PUBLIC, PASS(obj) :: FixOrientOfNptrs => obj_FixOrientOfNptrs
  !! Does nothing: the connectivity is not reordered.
  PROCEDURE, PUBLIC, PASS(obj) :: SetOrientation => obj_SetOrientation
  !! Sets all orientation data to one.
END TYPE TetrahedronH1DGLagrangeFE_

!----------------------------------------------------------------------------
!                                      TetrahedronH1DGLagrangeFEPointer_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-29
! summary: Nullable TetrahedronH1DGLagrangeFE pointer wrapper
!
! Holds a pointer to a `TetrahedronH1DGLagrangeFE_`. It is useful for
! arrays of pointers.
! The wrapper does not own its target. Keep another reference to the
! target if you must deallocate it.
!
TYPE :: TetrahedronH1DGLagrangeFEPointer_
  CLASS(TetrahedronH1DGLagrangeFE_), POINTER :: ptr => NULL()
  !! pointer to the element; null by default
END TYPE TetrahedronH1DGLagrangeFEPointer_

!----------------------------------------------------------------------------
!                               TetrahedronH1DGLagrangeFEPointer@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-07-12
! summary: Allocates an empty `TetrahedronH1DGLagrangeFE_`
!
! Allocates a new `TetrahedronH1DGLagrangeFE_` and returns a pointer to
! it. The element is not initiated.
!
! @note
! The caller owns the pointer. Call `ans%DEALLOCATE()` to reset the
! element. Then free it with the intrinsic `DEALLOCATE`.
! @endnote
!
! Returns:
!   ans : TYPE(TetrahedronH1DGLagrangeFE_), POINTER - the new element
!
! Examples
!
! - [test 1](|classes|TetrahedronH1DGLagrangeFE/examples/TetrahedronH1DGLagrangeFE_FixOrientOfNptrs_test_1.F90)
!
! See also: [[AbstractFE_]]

INTERFACE TetrahedronH1DGLagrangeFEPointer
  MODULE FUNCTION obj_TetrahedronH1DGLagrangeFEPointer1() RESULT(ans)
    TYPE(TetrahedronH1DGLagrangeFE_), POINTER :: ans
    !! the new, uninitiated element
  END FUNCTION obj_TetrahedronH1DGLagrangeFEPointer1
END INTERFACE TetrahedronH1DGLagrangeFEPointer

!----------------------------------------------------------------------------
!                                                  FixOrientOfNptrs@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-18
! summary: Leaves the connectivity unchanged
!
! A DG element needs no reordering of its connectivity.
! This routine replaces the version of the parent type and does nothing.
! It is kept so that callers can treat all elements alike.
!
! Examples
!
! - [test 1](|classes|TetrahedronH1DGLagrangeFE/examples/TetrahedronH1DGLagrangeFE_FixOrientOfNptrs_test_1.F90)
!
! See also: [[TetrahedronH1FE_]]

INTERFACE
  MODULE SUBROUTINE obj_FixOrientOfNptrs(obj, nptrs, tsize)
    CLASS(TetrahedronH1DGLagrangeFE_), INTENT(INOUT) :: obj
    !! the finite element
    INTEGER(I4B), INTENT(INOUT) :: nptrs(:)
    !! node numbers of the element; not changed
    INTEGER(I4B), INTENT(IN) :: tsize
    !! number of active entries in `nptrs`; not used
  END SUBROUTINE obj_FixOrientOfNptrs
END INTERFACE

!----------------------------------------------------------------------------
!                                                             SetOrientation
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-31
! summary: Sets all orientation flags to 1
!
! A DG element needs no orientation data.
! This routine sets the orientation of the cell, of every face and of
! every edge to 1. It replaces the version of the parent type.
!
! @note
! All arguments except `obj` are ignored. The routine does not read the
! orientation you pass.
! @endnote
!
! Examples
!
! - [test 1](|classes|TetrahedronH1DGLagrangeFE/examples/TetrahedronH1DGLagrangeFE_FixOrientOfNptrs_test_1.F90)
!
! See also: [[TetrahedronH1FE_]]

INTERFACE
  MODULE SUBROUTINE obj_SetOrientation( &
    obj, cellOrient, faceOrient, edgeOrient, tCell, tFace, tEdge, errCheck)
    CLASS(TetrahedronH1DGLagrangeFE_), INTENT(INOUT) :: obj
    !! the finite element
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: cellOrient(:)
    !! cell orientation; ignored
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: faceOrient(:, :)
    !! face orientations, three rows per face; ignored
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: edgeOrient(:)
    !! edge orientations; ignored
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: tCell
    !! number of active entries in `cellOrient`; ignored
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: tFace
    !! number of active columns in `faceOrient`; ignored
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: tEdge
    !! number of active entries in `edgeOrient`; ignored
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: errCheck
    !! error-check flag; ignored
  END SUBROUTINE obj_SetOrientation
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE TetrahedronH1DGLagrangeFE_Class
