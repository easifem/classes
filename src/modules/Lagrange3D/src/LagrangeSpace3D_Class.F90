
! This program is a part of EASIFEM library
! Copyright (C) 2020-2021  Vikas Sharma, Ph.D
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
! date: 27 Aug 2022
! summary: Space of Lagrange polynomial is defined

MODULE LagrangeSpace3D_Class
USE AbstractPolynomialSpace3D_Class, ONLY: AbstractPolynomialSpace3D_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Lagrange3D_Class, ONLY: Lagrange3D_
IMPLICIT NONE
PRIVATE

!----------------------------------------------------------------------------
!                                                          LagrangeSpace3D_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-27
! summary: A space of Lagrange polynomials in three variables
!
! `LagrangeSpace3D_` extends `AbstractPolynomialSpace3D_`.
! It holds one Lagrange basis function for each interpolation point.
! The private array `x` holds the basis functions.
! The parent type stores the order of the space.
!
! Use `Initiate` to build the space and `Deallocate` to free it.
! The function `LagrangeSpace3D` returns a space directly.
! Use `GetTotalBasis` and `GetBasis` to read the basis functions.
!
! See also: [[AbstractPolynomialSpace3D_]]

TYPE, EXTENDS(AbstractPolynomialSpace3D_) :: LagrangeSpace3D_
  PRIVATE
  TYPE(Lagrange3D_), ALLOCATABLE :: x(:)
  !! the Lagrange basis functions, one for each interpolation point
CONTAINS
  PRIVATE
  PROCEDURE, PUBLIC, PASS(obj) :: Initiate => obj_Initiate
  !! Initiate from the interpolation points
  PROCEDURE, PUBLIC, PASS(obj) :: Deallocate => obj_Deallocate
  !! Free the data
  PROCEDURE, PUBLIC, PASS(obj) :: Display => obj_Display
  !! Display the space
  PROCEDURE, PUBLIC, PASS(obj) :: GetTotalBasis => obj_GetTotalBasis
  !! Get the number of basis functions
  PROCEDURE, PUBLIC, PASS(obj) :: GetBasis => obj_GetBasis
  !! Get a copy of one basis function
  FINAL :: obj_Final
  !! Finalizer
END TYPE LagrangeSpace3D_

PUBLIC :: LagrangeSpace3D_

!----------------------------------------------------------------------------
!                                                    LagrangeSpace3DPointer_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Wrapper that holds a pointer to a `LagrangeSpace3D_`
!
! Use it to build arrays of pointers to Lagrange spaces.
! The pointer `ptr` is not associated at first.

TYPE :: LagrangeSpace3DPointer_
  CLASS(LagrangeSpace3D_), POINTER :: ptr => NULL()
  !! pointer to a Lagrange space
END TYPE LagrangeSpace3DPointer_

PUBLIC :: LagrangeSpace3DPointer_

!----------------------------------------------------------------------------
!                                                           Initiate@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-27
! summary: Initiates a Lagrange space from the interpolation points
!
! Builds one Lagrange basis function for each point of `x`.
! The `i`-th basis function is 1 at point `i` and 0 at the other points.
! The space stores `order` as its order.
! If `obj` already holds a space, the new space replaces it.
!
! @note
! `SIZE(x, 2)` must equal the number of points that `elemType` has at
! the given `order`. A debug build raises an error if it does not.
! @endnote
!
! Examples
!
! - [test 1](|classes|Lagrange3D/examples/Initiate_test_1.F90)
! - [test 2](|classes|Lagrange3D/examples/Initiate_test_2.F90)
! - [test 3](|classes|Lagrange3D/examples/Initiate_test_3.F90)
!
! See also: [[LagrangeSpace3D_:Deallocate]]

INTERFACE
  MODULE SUBROUTINE obj_Initiate(obj, x, order, varname1, varname2, &
    & varname3, elemType)
    CLASS(LagrangeSpace3D_), INTENT(INOUT) :: obj
    !! the Lagrange space to initiate
    REAL(DFP), INTENT(IN) :: x(:, :)
    !! interpolation points, `x(:, j)` is point `j`, so
    !! `SIZE(x, 1) = 3`
    INTEGER(I4B), INTENT(IN) :: order
    !! polynomial order
    CHARACTER(LEN=*), INTENT(IN) :: varname1
    !! name of the first variable
    CHARACTER(LEN=*), INTENT(IN) :: varname2
    !! name of the second variable
    CHARACTER(LEN=*), INTENT(IN) :: varname3
    !! name of the third variable
    INTEGER(I4B), INTENT(IN) :: elemType
    !! element type, for example `Tetrahedron` or `Hexahedron`
  END SUBROUTINE obj_Initiate
END INTERFACE

!----------------------------------------------------------------------------
!                                                    LagrangeSpace3D@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-27
! summary: Returns a Lagrange space from the interpolation points
!
! Returns a space with one Lagrange basis function per point of `x`.
! It initiates the result with [[LagrangeSpace3D_:Initiate]].
!
! Returns:
!   ans : `LagrangeSpace3D_` - the Lagrange space
!
! Examples
!
! - [test 1](|classes|Lagrange3D/examples/LagrangeSpace3D_test_1.F90)
!
! See also: [[LagrangeSpace3D_:Initiate]]

INTERFACE
  MODULE FUNCTION obj_LagrangeSpace3D1(x, order, varname1, &
      & varname2, varname3, elemType) RESULT(ans)
    REAL(DFP), INTENT(IN) :: x(:, :)
    !! interpolation points, `x(:, j)` is point `j`, so
    !! `SIZE(x, 1) = 3`
    INTEGER(I4B), INTENT(IN) :: order
    !! polynomial order
    CHARACTER(LEN=*), INTENT(IN) :: varname1
    !! name of the first variable
    CHARACTER(LEN=*), INTENT(IN) :: varname2
    !! name of the second variable
    CHARACTER(LEN=*), INTENT(IN) :: varname3
    !! name of the third variable
    INTEGER(I4B), INTENT(IN) :: elemType
    !! element type, for example `Tetrahedron` or `Hexahedron`
    TYPE(LagrangeSpace3D_) :: ans
    !! the Lagrange space
  END FUNCTION obj_LagrangeSpace3D1
END INTERFACE

INTERFACE LagrangeSpace3D
  MODULE PROCEDURE obj_LagrangeSpace3D1
END INTERFACE LagrangeSpace3D

PUBLIC :: LagrangeSpace3D

!----------------------------------------------------------------------------
!                                           LagrangeSpace3D_Pointer@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-04
! summary: Returns a pointer to a new Lagrange space
!
! Allocates a new `LagrangeSpace3D_` and initiates it with
! [[LagrangeSpace3D_:Initiate]].
! The caller must deallocate the pointer.
!
! Returns:
!   ans : `LagrangeSpace3D_` pointer - the new Lagrange space
!
! Examples
!
! - [test 1](|classes|Lagrange3D/examples/LagrangeSpace3D_Pointer_test_1.F90)
!
! See also: [[LagrangeSpace3D_:Initiate]]

INTERFACE
  MODULE FUNCTION obj_LagrangeSpace3D_Pointer1(x, order, varname1, &
    & varname2, varname3, elemType) RESULT(ans)
    REAL(DFP), INTENT(IN) :: x(:, :)
    !! interpolation points, `x(:, j)` is point `j`, so
    !! `SIZE(x, 1) = 3`
    INTEGER(I4B), INTENT(IN) :: order
    !! polynomial order
    CHARACTER(LEN=*), INTENT(IN) :: varname1
    !! name of the first variable
    CHARACTER(LEN=*), INTENT(IN) :: varname2
    !! name of the second variable
    CHARACTER(LEN=*), INTENT(IN) :: varname3
    !! name of the third variable
    INTEGER(I4B), INTENT(IN) :: elemType
    !! element type, for example `Tetrahedron` or `Hexahedron`
    CLASS(LagrangeSpace3D_), POINTER :: ans
    !! pointer to the new Lagrange space
  END FUNCTION obj_LagrangeSpace3D_Pointer1
END INTERFACE

INTERFACE LagrangeSpace3D_Pointer
  MODULE PROCEDURE obj_LagrangeSpace3D_Pointer1
END INTERFACE LagrangeSpace3D_Pointer

PUBLIC :: LagrangeSpace3D_Pointer

!----------------------------------------------------------------------------
!                                                         Deallocate@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-04
! summary: Frees the data of a Lagrange space
!
! Deallocates every basis function and the array that holds them.
! It also clears the data of the parent type.
! The space is empty afterwards.
! Calling it on an empty space does nothing.
!
! Examples
!
! - [test 1](|classes|Lagrange3D/examples/Deallocate_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_Deallocate(obj)
    CLASS(LagrangeSpace3D_), INTENT(INOUT) :: obj
    !! the Lagrange space to free
  END SUBROUTINE obj_Deallocate
END INTERFACE

!----------------------------------------------------------------------------
!                                                             Final@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-04
! summary: Finalizer of a Lagrange space
!
! The compiler calls this routine when a `LagrangeSpace3D_` object goes
! out of scope or when you deallocate it. Do not call it yourself.
! It frees the data of the space.
!
! See also: [[LagrangeSpace3D_:Deallocate]]

INTERFACE
  MODULE SUBROUTINE obj_Final(obj)
    TYPE(LagrangeSpace3D_), INTENT(INOUT) :: obj
    !! the Lagrange space to finalize
  END SUBROUTINE obj_Final
END INTERFACE

!----------------------------------------------------------------------------
!                                                            Display@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Displays a Lagrange space
!
! Writes `msg` first, then the order of the space.
! If the space holds basis functions, it then writes their number.
! After that it writes each basis function as `N(i)=`.
! For an empty space it writes `msg` and the order, and stops.
!
! Examples
!
! - [test 1](|classes|Lagrange3D/examples/Display_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_Display(obj, msg, unitno)
    CLASS(LagrangeSpace3D_), INTENT(IN) :: obj
    !! the Lagrange space to display
    CHARACTER(LEN=*), INTENT(IN) :: msg
    !! message to write before the data of the space
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitno
    !! unit number of the output
  END SUBROUTINE obj_Display
END INTERFACE

!----------------------------------------------------------------------------
!                                                      GetTotalBasis@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: Returns the number of basis functions of a Lagrange space
!
! The space has one basis function for each interpolation point.
! The result is 0 for an empty space.
!
! Returns:
!   ans : `INTEGER(I4B)` - the number of basis functions
!
! Examples
!
! - [test 1](|classes|Lagrange3D/examples/GetTotalBasis_test_1.F90)
!
! See also: [[LagrangeSpace3D_:GetBasis]]

INTERFACE
  MODULE FUNCTION obj_GetTotalBasis(obj) RESULT(ans)
    CLASS(LagrangeSpace3D_), INTENT(IN) :: obj
    !! the Lagrange space
    INTEGER(I4B) :: ans
    !! number of basis functions
  END FUNCTION obj_GetTotalBasis
END INTERFACE

!----------------------------------------------------------------------------
!                                                           GetBasis@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: Returns a copy of one basis function of a Lagrange space
!
! Returns the `i`-th basis function.
! It is 1 at interpolation point `i` and 0 at the other points.
! Call `EvalScalar` of the result to evaluate it at a point.
! The result is a copy, so a change to it does not change the space.
!
! @note
! `i` must be between 1 and the number of basis functions. A debug build
! raises an error if it is not.
! @endnote
!
! Returns:
!   ans : `Lagrange3D_` - the `i`-th basis function
!
! Examples
!
! - [test 1](|classes|Lagrange3D/examples/GetBasis_test_1.F90)
!
! See also: [[LagrangeSpace3D_:GetTotalBasis]], [[Lagrange3D_]]

INTERFACE
  MODULE FUNCTION obj_GetBasis(obj, i) RESULT(ans)
    CLASS(LagrangeSpace3D_), INTENT(IN) :: obj
    !! the Lagrange space
    INTEGER(I4B), INTENT(IN) :: i
    !! index of the basis function, that is, the index of the point
    !! where it is 1
    TYPE(Lagrange3D_) :: ans
    !! copy of the basis function
  END FUNCTION obj_GetBasis
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE LagrangeSpace3D_Class
