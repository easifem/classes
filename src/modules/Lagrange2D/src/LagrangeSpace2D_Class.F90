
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

MODULE LagrangeSpace2D_Class
USE AbstractPolynomialSpace2D_Class, ONLY: AbstractPolynomialSpace2D_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Lagrange2D_Class, ONLY: Lagrange2D_
IMPLICIT NONE
PRIVATE

!----------------------------------------------------------------------------
!                                                          LagrangeSpace2D_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-27
! summary: Space of Lagrange polynomials in two variables
!
! This type holds the Lagrange basis of one element. The basis has one
! polynomial for each interpolation point. Each polynomial is a
! `Lagrange2D_`. It is 1 at its own point and 0 at the other points.
!
! The type extends `AbstractPolynomialSpace2D_`, which stores the order of
! the space. Call `Initiate` to build the basis and `Deallocate` to free it.
!
! Call `GetTotalBasis` to get the number of polynomials. Call `GetBasis`
! to get one of them, for example to evaluate it at a point.
!
! Changes:
!   - 2026-12-16: Add `GetTotalBasis` and `GetBasis`
!
! Examples
!
! - [test 1](|classes|Lagrange2D/examples/LagrangeSpace2D_test_1.F90)
! - [test 2](|classes|Lagrange2D/examples/GetBasis_test_1.F90)
!   `GetBasis`
!
! See also: [[LagrangeSpace2D_:Initiate]], [[LagrangeSpace2D]]

TYPE, EXTENDS(AbstractPolynomialSpace2D_) :: LagrangeSpace2D_
  PRIVATE
  TYPE(Lagrange2D_), ALLOCATABLE :: x(:)
  !! the Lagrange polynomials, one for each interpolation point
CONTAINS
  PRIVATE
  PROCEDURE, PUBLIC, PASS(obj) :: Initiate => obj_Initiate
  !! builds the Lagrange basis from the interpolation points
  PROCEDURE, PUBLIC, PASS(obj) :: Deallocate => obj_Deallocate
  !! frees the basis and resets the order
  PROCEDURE, PUBLIC, PASS(obj) :: Display => obj_Display
  !! prints the space
  PROCEDURE, PUBLIC, PASS(obj) :: GetTotalBasis => obj_GetTotalBasis
  !! gets the number of basis polynomials
  PROCEDURE, PUBLIC, PASS(obj) :: GetBasis => obj_GetBasis
  !! gets a copy of one basis polynomial
  FINAL :: obj_Final
END TYPE LagrangeSpace2D_

PUBLIC :: LagrangeSpace2D_

!----------------------------------------------------------------------------
!                                                    LagrangeSpace2DPointer_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Wrapper of a pointer to `LagrangeSpace2D_`
!
! Use this type to build arrays of pointers to `LagrangeSpace2D_`.
! The pointer `ptr` is null by default.
!
! See also: [[LagrangeSpace2D_]]

TYPE :: LagrangeSpace2DPointer_
  CLASS(LagrangeSpace2D_), POINTER :: ptr => NULL()
  !! pointer to a Lagrange space
END TYPE LagrangeSpace2DPointer_

PUBLIC :: LagrangeSpace2DPointer_

!----------------------------------------------------------------------------
!                                                           Initiate@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-27
! summary: Build the Lagrange space from the interpolation points
!
! This routine builds one Lagrange polynomial for each point in `x`.
! It sets the order of the space to `order`.
!
! The routine does the following.
!
! 1. Calls `Deallocate` to free the old basis, if there is one.
! 2. Builds the Vandermonde matrix of the points.
! 3. Inverts it with an LU decomposition.
! 4. Builds each polynomial from one column of the inverse.
!
! You can call `Initiate` again on the same object. The new basis
! replaces the old one.
!
! @note
! The number of columns of `x` must equal the number of terms of the
! polynomial space of `order` on `elemType`. The debug build raises an
! error if it does not.
! @endnote
!
! Changes:
!   - 2026-12-16: Free the old basis first, so a second call works
!   - 2026-12-16: The debug build checks the number of points
!
! Examples
!
! - [test 1](|classes|Lagrange2D/examples/Initiate_test_1.F90)
! - [test 2](|classes|Lagrange2D/examples/Initiate_test_2.F90)
! - [test 3](|classes|Lagrange2D/examples/Initiate_test_3.F90)
!
! See also: [[LagrangeSpace2D]], [[LagrangeSpace2D_Pointer]]

INTERFACE
  MODULE SUBROUTINE obj_Initiate(obj, x, order, varname1, varname2, elemType)
    CLASS(LagrangeSpace2D_), INTENT(INOUT) :: obj
    !! the Lagrange space to build
    REAL(DFP), INTENT(IN) :: x(:, :)
    !! interpolation points, one point per column
    INTEGER(I4B), INTENT(IN) :: order
    !! polynomial order
    CHARACTER(LEN=*), INTENT(IN) :: varname1
    !! name of the first variable, for example "x"
    CHARACTER(LEN=*), INTENT(IN) :: varname2
    !! name of the second variable, for example "y"
    INTEGER(I4B), INTENT(IN) :: elemType
    !! element type, `Triangle` or `Quadrangle`
  END SUBROUTINE obj_Initiate
END INTERFACE

!----------------------------------------------------------------------------
!                                                    LagrangeSpace2D@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-27
! summary: Return the Lagrange space of the given points
!
! This function returns a `LagrangeSpace2D_` with one Lagrange polynomial
! for each point in `x`. It works like `Initiate`.
!
! Examples
!
! - [test 1](|classes|Lagrange2D/examples/LagrangeSpace2D_test_1.F90)
!
! See also: [[LagrangeSpace2D_:Initiate]]

INTERFACE
  MODULE FUNCTION obj_LagrangeSpace2D1(x, order, varname1, varname2, &
    & elemType) RESULT(ans)
    REAL(DFP), INTENT(IN) :: x(:, :)
    !! interpolation points, one point per column
    INTEGER(I4B), INTENT(IN) :: order
    !! polynomial order
    CHARACTER(LEN=*), INTENT(IN) :: varname1
    !! name of the first variable, for example "x"
    CHARACTER(LEN=*), INTENT(IN) :: varname2
    !! name of the second variable, for example "y"
    INTEGER(I4B), INTENT(IN) :: elemType
    !! element type, `Triangle` or `Quadrangle`
    TYPE(LagrangeSpace2D_) :: ans
    !! the Lagrange space
  END FUNCTION obj_LagrangeSpace2D1
END INTERFACE

INTERFACE LagrangeSpace2D
  MODULE PROCEDURE obj_LagrangeSpace2D1
END INTERFACE LagrangeSpace2D

PUBLIC :: LagrangeSpace2D

!----------------------------------------------------------------------------
!                                           LagrangeSpace2D_Pointer@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-04
! summary: Return a pointer to the Lagrange space of the given points
!
! This function allocates a new `LagrangeSpace2D_` and returns a pointer
! to it. The space has one Lagrange polynomial for each point in `x`.
!
! @note
! The caller owns the returned pointer. Deallocate it when done.
! @endnote
!
! Examples
!
! - [test 1](|classes|Lagrange2D/examples/LagrangeSpace2D_Pointer_test_1.F90)
!
! See also: [[LagrangeSpace2D_:Initiate]]

INTERFACE
  MODULE FUNCTION obj_LagrangeSpace2D_Pointer1(x, order, varname1, varname2, &
    & elemType) RESULT(ans)
    REAL(DFP), INTENT(IN) :: x(:, :)
    !! interpolation points, one point per column
    INTEGER(I4B), INTENT(IN) :: order
    !! polynomial order
    CHARACTER(LEN=*), INTENT(IN) :: varname1
    !! name of the first variable, for example "x"
    CHARACTER(LEN=*), INTENT(IN) :: varname2
    !! name of the second variable, for example "y"
    INTEGER(I4B), INTENT(IN) :: elemType
    !! element type, `Triangle` or `Quadrangle`
    CLASS(LagrangeSpace2D_), POINTER :: ans
    !! pointer to the Lagrange space
  END FUNCTION obj_LagrangeSpace2D_Pointer1
END INTERFACE

INTERFACE LagrangeSpace2D_Pointer
  MODULE PROCEDURE obj_LagrangeSpace2D_Pointer1
END INTERFACE LagrangeSpace2D_Pointer

PUBLIC :: LagrangeSpace2D_Pointer

!----------------------------------------------------------------------------
!                                                         Deallocate@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-04
! summary: Free the Lagrange space
!
! This routine frees every polynomial of the space and resets the order
! to zero. It is safe to call on a space that is not initiated.
!
! Examples
!
! - [test 1](|classes|Lagrange2D/examples/Deallocate_test_1.F90)
!
! See also: [[LagrangeSpace2D_:Initiate]]

INTERFACE
  MODULE SUBROUTINE obj_Deallocate(obj)
    CLASS(LagrangeSpace2D_), INTENT(INOUT) :: obj
    !! the Lagrange space to free
  END SUBROUTINE obj_Deallocate
END INTERFACE

!----------------------------------------------------------------------------
!                                                             Final@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-04
! summary: Finalizer of the Lagrange space
!
! The compiler calls this routine when a `LagrangeSpace2D_` object goes
! out of scope. It frees the polynomials of the space, as `Deallocate` does.
!
! See also: [[LagrangeSpace2D_:Deallocate]]

INTERFACE
  MODULE SUBROUTINE obj_Final(obj)
    TYPE(LagrangeSpace2D_), INTENT(INOUT) :: obj
    !! the Lagrange space to finalize
  END SUBROUTINE obj_Final
END INTERFACE

!----------------------------------------------------------------------------
!                                                            Display@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Display the Lagrange space
!
! This routine writes the Lagrange space to the screen or to a unit.
! It writes `msg` first, then the order of the space.
! If the space holds basis functions, it then writes their total number.
! After that it writes each basis function as `N(i)=`.
!
! Changes:
!   - 2026-12-16: Write `msg`
!
! Examples
!
! - [test 1](|classes|Lagrange2D/examples/Display_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_Display(obj, msg, unitno)
    CLASS(LagrangeSpace2D_), INTENT(IN) :: obj
    !! the Lagrange space to display
    CHARACTER(LEN=*), INTENT(IN) :: msg
    !! message to write before the space
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitno
    !! unit number of the output; if absent, the routine writes to
    !! the screen
  END SUBROUTINE obj_Display
END INTERFACE

!----------------------------------------------------------------------------
!                                                      GetTotalBasis@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: Get the number of basis polynomials of the Lagrange space
!
! This function returns the number of Lagrange polynomials in the space.
! It equals the number of interpolation points.
!
! If the space is not initiated, the function returns 0.
!
! Returns:
!   ans : INTEGER(I4B) - number of basis polynomials
!
! Examples
!
! - [test 1](|classes|Lagrange2D/examples/GetTotalBasis_test_1.F90)
!
! See also: [[LagrangeSpace2D_:GetBasis]]

INTERFACE
  MODULE FUNCTION obj_GetTotalBasis(obj) RESULT(ans)
    CLASS(LagrangeSpace2D_), INTENT(IN) :: obj
    !! the Lagrange space
    INTEGER(I4B) :: ans
    !! number of basis polynomials
  END FUNCTION obj_GetTotalBasis
END INTERFACE

!----------------------------------------------------------------------------
!                                                           GetBasis@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: Get one basis polynomial of the Lagrange space
!
! This function returns the `i`th Lagrange polynomial of the space. It is
! 1 at the `i`th interpolation point and 0 at the other points.
!
! The result is a copy. It stays valid after you deallocate the space.
! Call its `EvalScalar` method to evaluate it at a point.
!
! @note
! Call `Initiate` first. The index `i` must be between 1 and
! `GetTotalBasis()`. The debug build raises an error if it is not.
! @endnote
!
! Returns:
!   ans : `Lagrange2D_` - copy of the `i`th basis polynomial
!
! Examples
!
! - [test 1](|classes|Lagrange2D/examples/GetBasis_test_1.F90)
! - [test 2](|classes|Lagrange2D/examples/GetBasis_test_2.F90)
!
! See also: [[LagrangeSpace2D_:GetTotalBasis]], [[Lagrange2D_]]

INTERFACE
  MODULE FUNCTION obj_GetBasis(obj, i) RESULT(ans)
    CLASS(LagrangeSpace2D_), INTENT(IN) :: obj
    !! the Lagrange space
    INTEGER(I4B), INTENT(IN) :: i
    !! index of the polynomial, `1 <= i <= GetTotalBasis()`
    TYPE(Lagrange2D_) :: ans
    !! copy of the `i`th basis polynomial
  END FUNCTION obj_GetBasis
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE LagrangeSpace2D_Class
