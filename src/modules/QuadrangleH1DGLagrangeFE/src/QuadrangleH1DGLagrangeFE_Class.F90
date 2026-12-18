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
! summary: QuadrangleH1DGLagrangeFE public interfaces
!
! Defines the finite element type, its pointer wrapper and the procedures
! declared in this module. Implementations reside in the corresponding
! submodule.
!
MODULE QuadrangleH1DGLagrangeFE_Class
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: LGT
USE QuadrangleH1LagrangeFE_Class, ONLY: QuadrangleH1LagrangeFE_
IMPLICIT NONE
PRIVATE

PUBLIC :: QuadrangleH1DGLagrangeFE_
PUBLIC :: QuadrangleH1DGLagrangeFEPointer_
PUBLIC :: QuadrangleH1DGLagrangeFEPointer

!----------------------------------------------------------------------------
!                                                  QuadrangleH1DGLagrangeFE_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-29
! summary: Discontinuous Galerkin Lagrange finite element on a quadrangle
!
! This type is a quadrangle Lagrange finite element for discontinuous
! Galerkin (DG) methods. It extends `QuadrangleH1LagrangeFE_` and adds
! no data components. It keeps the initialization state and the basis
! options of the parent type.
!
! In DG, each element owns its nodes, so it needs no orientation. The
! type overrides two methods for this reason.
!
! 1. `SetOrientation` stores the unit orientation for all cells, faces
!    and edges. It ignores the orientation the caller supplies.
! 2. `FixOrientOfNptrs` leaves the connectivity unchanged.
!
! The factory `QuadrangleH1DGLagrangeFEPointer` allocates a new target.
! The caller owns it. To free it, call `DEALLOCATE` of the object first.
! Then use the intrinsic `DEALLOCATE` on the pointer.
!
! Examples
!
! - [test 1](|classes|QuadrangleH1FE/examples/FixOrientOfNptrs_test_1.F90)
!
! See also: [[QuadrangleH1LagrangeFE_]]

TYPE, EXTENDS(QuadrangleH1LagrangeFE_) :: QuadrangleH1DGLagrangeFE_
CONTAINS
  ! Methods overridden from QuadrangleH1LagrangeFE_
  !@Methods
  PROCEDURE, PUBLIC, PASS(obj) :: FixOrientOfNptrs => obj_FixOrientOfNptrs
  !! Leaves the node connectivity unchanged
  PROCEDURE, PUBLIC, PASS(obj) :: SetOrientation => obj_SetOrientation
  !! Stores the unit orientation for all cells, faces and edges
  ! Deferred methods from AbstractFE_
  !@Methods
END TYPE QuadrangleH1DGLagrangeFE_

!----------------------------------------------------------------------------
!                                            QuadrangleH1DGLagrangeFEPointer_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-29
! summary: Nullable pointer to a `QuadrangleH1DGLagrangeFE_`
!
! This type wraps a pointer to a `QuadrangleH1DGLagrangeFE_` target. It
! is useful for arrays of finite element pointers.
!
! The pointer `ptr` starts as `NULL()`. The wrapper does not own its
! target. Keep a separate owning reference if you need to free the
! target later.

TYPE :: QuadrangleH1DGLagrangeFEPointer_
  CLASS(QuadrangleH1DGLagrangeFE_), POINTER :: ptr => NULL()
  !! Pointer to the finite element; `NULL()` until it is associated
END TYPE QuadrangleH1DGLagrangeFEPointer_

!----------------------------------------------------------------------------
!                                    QuadrangleH1DGLagrangeFEPointer@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-07-12
! summary: Allocate an uninitialized finite element target
!
! Allocates a new `QuadrangleH1DGLagrangeFE_` and returns a pointer to
! it. The element is not initialized. Call `Initiate` before you use it.
!
! The caller owns the target. To free it, call its `DEALLOCATE` binding
! first. Then use the intrinsic `DEALLOCATE` on the pointer.
!
! Returns:
!   ans : POINTER to `QuadrangleH1DGLagrangeFE_` - the new target
!
! Examples
!
! - [test 1](|classes|QuadrangleH1FE/examples/FixOrientOfNptrs_test_1.F90)
! - [test 2](|classes|QuadrangleH1DGLagrangeFE/examples/QuadrangleH1DGLagrangeFE_FixOrientOfNptrs_test_1.F90)
!
! See also: [[QuadrangleH1DGLagrangeFE_]]

INTERFACE QuadrangleH1DGLagrangeFEPointer
  MODULE FUNCTION obj_QuadrangleH1DGLagrangeFEPointer1() RESULT(ans)
    TYPE(QuadrangleH1DGLagrangeFE_), POINTER :: ans
    !! Allocated finite element target returned to the caller.
  END FUNCTION obj_QuadrangleH1DGLagrangeFEPointer1
END INTERFACE QuadrangleH1DGLagrangeFEPointer

!----------------------------------------------------------------------------
!                                                  FixOrientOfNptrs@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-18
! summary: Leaves the node connectivity unchanged
!
! Does nothing. A DG element needs no reordering of its connectivity.
! This routine replaces the reordering of `QuadrangleH1LagrangeFE_`.
!
! Examples
!
! - [test 1](|classes|QuadrangleH1FE/examples/FixOrientOfNptrs_test_1.F90)
! - [test 2](|classes|QuadrangleH1DGLagrangeFE/examples/QuadrangleH1DGLagrangeFE_FixOrientOfNptrs_test_1.F90)
!
! See also: [[QuadrangleH1LagrangeFE_]]

INTERFACE
  MODULE SUBROUTINE obj_FixOrientOfNptrs(obj, nptrs, tsize)
    CLASS(QuadrangleH1DGLagrangeFE_), INTENT(INOUT) :: obj
    !! Finite element object of the declared class.
    INTEGER(I4B), INTENT(INOUT) :: nptrs(:)
    !! Node connectivity; it is not changed.
    INTEGER(I4B), INTENT(IN) :: tsize
    !! Number of active connectivity entries; it is not used.
  END SUBROUTINE obj_FixOrientOfNptrs
END INTERFACE

!----------------------------------------------------------------------------
!                                                             SetOrientation
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-31
! summary: Stores the unit orientation for all cells, faces and edges
!
! Sets the cell, face and edge orientations of the element to one. A DG
! element needs no orientation, so the routine ignores every argument.
! It replaces the routine of `QuadrangleH1LagrangeFE_`.
!
! Examples
!
! - [test 1](|classes|QuadrangleH1FE/examples/FixOrientOfNptrs_test_1.F90)
! - [test 2](|classes|QuadrangleH1DGLagrangeFE/examples/QuadrangleH1DGLagrangeFE_FixOrientOfNptrs_test_1.F90)
!
! See also: [[QuadrangleH1LagrangeFE_]]

INTERFACE
  MODULE SUBROUTINE obj_SetOrientation( &
    obj, cellOrient, faceOrient, edgeOrient, tCell, tFace, tEdge, errCheck)
    CLASS(QuadrangleH1DGLagrangeFE_), INTENT(INOUT) :: obj
    !! Finite element object of the declared class.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: cellOrient(:)
    !! Cell orientation; it is not used.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: faceOrient(:, :)
    !! Face orientation; it is not used.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: edgeOrient(:)
    !! Edge orientation; it is not used.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: tCell
    !! Size of `cellOrient`; it is not used.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: tFace
    !! Number of face columns of `faceOrient`; it is not used.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: tEdge
    !! Size of `edgeOrient`; it is not used.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: errCheck
    !! Debug check control; it is not used.
  END SUBROUTINE obj_SetOrientation
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE QuadrangleH1DGLagrangeFE_Class
