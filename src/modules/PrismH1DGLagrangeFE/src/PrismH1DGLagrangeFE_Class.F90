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
! summary: PrismH1DGLagrangeFE public interfaces
!
! Defines the finite element type, its pointer wrapper and the procedures
! declared in this module. Implementations reside in the corresponding H1DGFE
! submodule.
!
MODULE PrismH1DGLagrangeFE_Class
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: LGT
USE PrismH1LagrangeFE_Class, ONLY: PrismH1LagrangeFE_
IMPLICIT NONE
PRIVATE

PUBLIC :: PrismH1DGLagrangeFE_
PUBLIC :: PrismH1DGLagrangeFEPointer_
PUBLIC :: PrismH1DGLagrangeFEPointer

!----------------------------------------------------------------------------
!                                              PrismH1DGLagrangeFE_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-29
! summary: Discontinuous Galerkin Lagrange element on a prism
!
! `PrismH1DGLagrangeFE_` extends `PrismH1LagrangeFE_`. It adds no data
! components. It uses the same Lagrange basis as its parent.
!
! A discontinuous Galerkin (DG) element needs no node reordering and no
! orientation. The type therefore overrides two bindings:
!
! - `FixOrientOfNptrs` leaves the connectivity as it is.
! - `SetOrientation` sets a unit orientation.
!
! The pointer function `PrismH1DGLagrangeFEPointer` allocates an empty
! object. The caller owns it. To free it, call its `DEALLOCATE` binding
! and then the intrinsic `DEALLOCATE`.
!
TYPE, EXTENDS(PrismH1LagrangeFE_) :: PrismH1DGLagrangeFE_

CONTAINS
  ! Methods overriding those of AbstractFE_
  !@Methods
  PROCEDURE, PUBLIC, PASS(obj) :: FixOrientOfNptrs => obj_FixOrientOfNptrs
  PROCEDURE, PUBLIC, PASS(obj) :: SetOrientation => obj_SetOrientation
  ! Deferred methods from AbstractFE_
  !@Methods

END TYPE PrismH1DGLagrangeFE_

!----------------------------------------------------------------------------
!                                      PrismH1DGLagrangeFEPointer_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-29
! summary: Pointer wrapper for `PrismH1DGLagrangeFE_`
!
! The wrapper holds one polymorphic pointer to a `PrismH1DGLagrangeFE_`
! object. The pointer is null at first. Use the wrapper to build arrays
! of pointers.
!
! The wrapper does not own its target. The caller must keep an owning
! reference and free the target.
!
TYPE :: PrismH1DGLagrangeFEPointer_
  CLASS(PrismH1DGLagrangeFE_), POINTER :: ptr => NULL()
  !! Pointer to the element object. It is null at first.
END TYPE PrismH1DGLagrangeFEPointer_

!----------------------------------------------------------------------------
!                               PrismH1DGLagrangeFEPointer@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-07-12
! summary: Allocate an empty element and return a pointer to it
!
! This function allocates a new `PrismH1DGLagrangeFE_` object. It does
! not initiate the object.
!
! The caller owns the allocation. To free it, call the `DEALLOCATE`
! binding of the object, then the intrinsic `DEALLOCATE` on the pointer.
!
! Returns:
! ans : TYPE(PrismH1DGLagrangeFE_) - pointer to the new element
!
! Examples
!
! - [test 1](|classes|PrismH1DGLagrangeFE/examples/PrismH1DGLagrangeFE_FixOrientOfNptrs_test_1.F90)
!
! See also: [[AbstractFE_]]

INTERFACE PrismH1DGLagrangeFEPointer
  MODULE FUNCTION obj_PrismH1DGLagrangeFEPointer1() RESULT(ans)
    TYPE(PrismH1DGLagrangeFE_), POINTER :: ans
    !! Pointer to the new element.
  END FUNCTION obj_PrismH1DGLagrangeFEPointer1
END INTERFACE PrismH1DGLagrangeFEPointer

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
! - [test 1](|classes|PrismH1DGLagrangeFE/examples/PrismH1DGLagrangeFE_FixOrientOfNptrs_test_1.F90)
!
! See also: [[AbstractFE_]]

INTERFACE
  MODULE SUBROUTINE obj_FixOrientOfNptrs(obj, nptrs, tsize)
    CLASS(PrismH1DGLagrangeFE_), INTENT(INOUT) :: obj
    !! DG Lagrange prism element.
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
! - [test 1](|classes|PrismH1DGLagrangeFE/examples/PrismH1DGLagrangeFE_FixOrientOfNptrs_test_1.F90)
!
! See also: [[PrismH1LagrangeFE_]]

INTERFACE
  MODULE SUBROUTINE obj_SetOrientation( &
    obj, cellOrient, faceOrient, edgeOrient, tCell, tFace, tEdge, errCheck)
    CLASS(PrismH1DGLagrangeFE_), INTENT(INOUT) :: obj
    !! DG Lagrange prism element. Its orientation is set to 1.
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

END MODULE PrismH1DGLagrangeFE_Class
