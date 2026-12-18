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
! summary: TriangleH1DGLagrangeFE public interfaces
!
! Defines the finite element type, its pointer wrapper and the procedures
! declared in this module. Implementations reside in the corresponding H1DGFE
! submodule.
!
MODULE TriangleH1DGLagrangeFE_Class
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: ElemShapeData_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: LGT
USE TriangleH1LagrangeFE_Class, ONLY: TriangleH1LagrangeFE_
IMPLICIT NONE
PRIVATE

PUBLIC :: TriangleH1DGLagrangeFE_
PUBLIC :: TriangleH1DGLagrangeFEPointer_
PUBLIC :: TriangleH1DGLagrangeFEPointer

!----------------------------------------------------------------------------
!                                                TriangleH1DGLagrangeFE_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-29
! summary: Broken H1 spaces on triangle for Lagrange polynomials
!
! Lagrange finite element on a triangle for discontinuous Galerkin (DG)
! methods. Neighbouring elements need not share values on their facets.
!
! The type extends [[TriangleH1LagrangeFE_]] and adds no components.
! It inherits all methods from that type, except the two below.
! Both methods ignore the orientation of the element, because DG
! elements need none.
!
TYPE, EXTENDS(TriangleH1LagrangeFE_) :: TriangleH1DGLagrangeFE_
CONTAINS
  ! Methods overriding those of TriangleH1FE_
  !@Methods
  PROCEDURE, PUBLIC, PASS(obj) :: FixOrientOfNptrs => obj_FixOrientOfNptrs
  !! Does nothing: the connectivity is not reordered.
  PROCEDURE, PUBLIC, PASS(obj) :: SetOrientation => obj_SetOrientation
  !! Sets all orientation data to one.
  ! Deferred methods from AbstractFE_
  !@Methods
END TYPE TriangleH1DGLagrangeFE_

!----------------------------------------------------------------------------
!                                         TriangleH1DGLagrangeFEPointer_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-31
! summary: Nullable TriangleH1DGLagrangeFE pointer wrapper
!
! Holds a pointer to a [[TriangleH1DGLagrangeFE_]] object. Use it to
! build arrays of element pointers.
!
! The pointer `ptr` is null at the start. The wrapper does not own its
! target. Keep another reference to the target, so that you can
! deallocate it.
!
TYPE :: TriangleH1DGLagrangeFEPointer_
  CLASS(TriangleH1DGLagrangeFE_), POINTER :: ptr => NULL()
  !! Pointer to the finite element object; null by default.
END TYPE TriangleH1DGLagrangeFEPointer_

!----------------------------------------------------------------------------
!                                  TriangleH1DGLagrangeFEPointer@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-31
! summary: Allocate an uninitialized `TriangleH1DGLagrangeFE_` object
!
! Allocates a new `TriangleH1DGLagrangeFE_` object and returns a
! pointer to it. The routine does not call `Initiate`.
!
! You own the new object. When you finish, call its `DEALLOCATE`
! binding, then deallocate the pointer with the intrinsic `DEALLOCATE`.
!
! Returns:
!   ans : `TYPE(TriangleH1DGLagrangeFE_)` - pointer to the new object
!
! Examples
!
! - [test 1](|classes|TriangleH1FE/examples/FixOrientOfNptrs_test_1.F90)
! - [test 2](|classes|TriangleH1DGLagrangeFE/examples/TriangleH1DGLagrangeFE_FixOrientOfNptrs_test_1.F90)
!
! See also: [[TriangleH1DGLagrangeFE_]]

INTERFACE TriangleH1DGLagrangeFEPointer
  MODULE FUNCTION obj_TriangleH1DGLagrangeFEPointer1() RESULT(ans)
    TYPE(TriangleH1DGLagrangeFE_), POINTER :: ans
    !! Allocated finite element target returned to the caller.
  END FUNCTION obj_TriangleH1DGLagrangeFEPointer1
END INTERFACE TriangleH1DGLagrangeFEPointer

!----------------------------------------------------------------------------
!                                                  FixOrientOfNptrs@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-18
! summary: Leave the connectivity unchanged
!
! Does nothing. A DG element needs no reordering of its connectivity.
! The type overrides this method from [[TriangleH1FE_]] for that reason.
!
! Examples
!
! - [test 1](|classes|TriangleH1FE/examples/FixOrientOfNptrs_test_1.F90)
! - [test 2](|classes|TriangleH1DGLagrangeFE/examples/TriangleH1DGLagrangeFE_FixOrientOfNptrs_test_1.F90)
!
! See also: [[TriangleH1FE_:FixOrientOfNptrs]]

INTERFACE
  MODULE SUBROUTINE obj_FixOrientOfNptrs(obj, nptrs, tsize)
    CLASS(TriangleH1DGLagrangeFE_), INTENT(INOUT) :: obj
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
! summary: Set all orientation data to one
!
! Stores the value one as the orientation of the cell, of every face
! and of every edge. A DG element needs no orientation.
! The type overrides this method from [[TriangleH1FE_]] for that reason.
!
! @note
! The routine ignores all arguments. The values you pass are not
! stored.
! @endnote
!
! Examples
!
! - [test 1](|classes|TriangleH1FE/examples/FixOrientOfNptrs_test_1.F90)
! - [test 2](|classes|TriangleH1DGLagrangeFE/examples/TriangleH1DGLagrangeFE_FixOrientOfNptrs_test_1.F90)
!
! See also: [[TriangleH1FE_:SetOrientation]]

INTERFACE
  MODULE SUBROUTINE obj_SetOrientation( &
    obj, cellOrient, faceOrient, edgeOrient, tCell, tFace, tEdge, errCheck)
    CLASS(TriangleH1DGLagrangeFE_), INTENT(INOUT) :: obj
    !! Finite element object of the declared class.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: cellOrient(:)
    !! Cell orientation data; ignored.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: faceOrient(:, :)
    !! Face orientation data, one column per face; ignored.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: edgeOrient(:)
    !! Edge orientation data; ignored.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: tCell
    !! Number of active entries in `cellOrient`; ignored.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: tFace
    !! Number of active columns in `faceOrient`; ignored.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: tEdge
    !! Number of active entries in `edgeOrient`; ignored.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: errCheck
    !! Check flag; ignored.
  END SUBROUTINE obj_SetOrientation
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE TriangleH1DGLagrangeFE_Class
