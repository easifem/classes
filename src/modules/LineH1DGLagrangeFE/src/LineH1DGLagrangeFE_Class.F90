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
! summary: Broken H1 spaces on Line elements using Lagrange polynomials
!
! Defines the finite element type, its pointer wrapper and the procedures
! declared in this module. Implementations reside in the corresponding H1DGFE
! submodule.
!
MODULE LineH1DGLagrangeFE_Class
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE LineH1LagrangeFE_Class, ONLY: LineH1LagrangeFE_
IMPLICIT NONE
PRIVATE

PUBLIC :: LineH1DGLagrangeFE_
PUBLIC :: LineH1DGLagrangeFEPointer_
PUBLIC :: LineH1DGLagrangeFEPointer

!----------------------------------------------------------------------------
!                                                        LineH1DGLagrangeFE_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-29
! summary: Broken H1 space on a line element, Lagrange basis
!
! Finite element for a broken H1 (discontinuous Galerkin) space on a line.
! It extends [[LineH1LagrangeFE_]] and uses the Lagrange basis.
!
! The type adds no data components. It overrides two bindings.
! A broken space needs no orientation, so both bindings ignore the
! orientation of the element.
!
! Examples
!
! - [test 1](|classes|LineH1DGLagrangeFE/examples/FixOrientOfNptrs_test_1.F90)
!
! See also: [[LineH1LagrangeFE_]]

TYPE, EXTENDS(LineH1LagrangeFE_) :: LineH1DGLagrangeFE_
CONTAINS
  PROCEDURE, PUBLIC, PASS(obj) :: FixOrientOfNptrs => obj_FixOrientOfNptrs
  !! Does nothing; keeps the connectivity.
  PROCEDURE, PUBLIC, PASS(obj) :: SetOrientation => obj_SetOrientation
  !! Sets unit orientation.
END TYPE LineH1DGLagrangeFE_

!----------------------------------------------------------------------------
!                                             LineH1DGLagrangeFEPointer_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-31
! summary: Nullable LineH1DGLagrangeFE pointer wrapper
!
! Wraps a pointer to a [[LineH1DGLagrangeFE_]] object.
! Use it to build arrays of pointers.
! The component `ptr` is null by default.
!
! @note
! The wrapper does not own its target.
! Keep another reference to the target if you must deallocate it later.
! @endnote
TYPE :: LineH1DGLagrangeFEPointer_
  CLASS(LineH1DGLagrangeFE_), POINTER :: ptr => NULL()
  !! Pointer to the finite element object
END TYPE LineH1DGLagrangeFEPointer_

!----------------------------------------------------------------------------
!                                       LineH1DGLagrangeFEPointer@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-31
! summary: Allocate an uninitialized finite element target
!
! Allocates a new `LineH1DGLagrangeFE_` object and returns a pointer to it.
! The object is not initiated. Call `Initiate` before you use it.
!
! You own the new object. When you finish, call its `DEALLOCATE` binding
! to reset it. Then use the intrinsic `DEALLOCATE` on the pointer.
!
! Examples
!
! - [test 1](|classes|LineH1DGLagrangeFE/examples/FixOrientOfNptrs_test_1.F90)
!
INTERFACE LineH1DGLagrangeFEPointer
  MODULE FUNCTION obj_LineH1DGLagrangeFEPointer1() RESULT(ans)
    TYPE(LineH1DGLagrangeFE_), POINTER :: ans
    !! Pointer to the new, uninitiated object.
  END FUNCTION obj_LineH1DGLagrangeFEPointer1
END INTERFACE LineH1DGLagrangeFEPointer

!----------------------------------------------------------------------------
!                                                  FixOrientOfNptrs@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-18
! summary: Do not reorder connectivity
!
! Leaves the node connectivity unchanged.
!
! A broken H1 space needs no reordering of nodes. This routine replaces
! the version of the parent class and does nothing.
!
! Examples
!
! - [test 1](|classes|LineH1DGLagrangeFE/examples/FixOrientOfNptrs_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_FixOrientOfNptrs(obj, nptrs, tsize)
    CLASS(LineH1DGLagrangeFE_), INTENT(INOUT) :: obj
    !! Finite element object.
    INTEGER(I4B), INTENT(INOUT) :: nptrs(:)
    !! Node connectivity. It is not changed.
    INTEGER(I4B), INTENT(IN) :: tsize
    !! Number of entries of `nptrs`. It is not used.
  END SUBROUTINE obj_FixOrientOfNptrs
END INTERFACE

!----------------------------------------------------------------------------
!                                                             SetOrientation
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-31
! summary: Sets unit orientation; DG needs no orientation
!
! Sets the orientation of the cell, faces and edges to 1.
! A broken H1 space needs no orientation. This routine replaces the
! version of [[LineH1FE_]] and ignores all its arguments.
!
! Examples
!
! - [test 1](|classes|LineH1DGLagrangeFE/examples/FixOrientOfNptrs_test_1.F90)
!
INTERFACE
  MODULE SUBROUTINE obj_SetOrientation( &
    obj, cellOrient, faceOrient, edgeOrient, tCell, tFace, tEdge, errCheck)
    CLASS(LineH1DGLagrangeFE_), INTENT(INOUT) :: obj
    !! Finite element object.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: cellOrient(:)
    !! Cell orientation. It is ignored.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: faceOrient(:, :)
    !! Face orientation. It is ignored.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: edgeOrient(:)
    !! Edge orientation. It is ignored.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: tCell
    !! Number of cell entries. It is ignored.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: tFace
    !! Number of face columns. It is ignored.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: tEdge
    !! Number of edge entries. It is ignored.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: errCheck
    !! Error-check flag. It is ignored.
  END SUBROUTINE obj_SetOrientation
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE LineH1DGLagrangeFE_Class
