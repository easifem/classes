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

MODULE Lagrange1D_Class
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Polynomial1D_Class, ONLY: Polynomial1D_
IMPLICIT NONE
PRIVATE

!----------------------------------------------------------------------------
!                                                    Lagrange1D_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-07-26
! summary: A Lagrange polynomial in one dimension
!
! `Lagrange1D_` extends `Polynomial1D_`. It adds no components of its own.
! It stores one Lagrange polynomial as a sum of monomials, with a
! coefficient for each degree.
!
! The i-th Lagrange polynomial of a set of points is 1 at the i-th point.
! It is 0 at all the other points. The order is the number of points
! minus 1.
!
! Use `Initiate` to build one polynomial. Use `Lagrange1D` to build one
! as a function result. Use `Deallocate` of `Polynomial1D_` to reset it.
!
! Examples
!
! - [test 1](|classes|Lagrange1D/examples/Initiate_test_1.F90)
! - [test 2](|classes|Lagrange1D/examples/Lagrange1D_test_1.F90)
!
! See also: [[Polynomial1D_]]

TYPE, EXTENDS(Polynomial1D_) :: Lagrange1D_
  PRIVATE
CONTAINS
  PRIVATE
  PROCEDURE, PASS(obj) :: Initiate1 => obj_Initiate1
  !! Initiate the i-th polynomial from the points
  PROCEDURE, PASS(obj) :: Initiate2 => obj_Initiate2
  !! Initiate the i-th polynomial from a Vandermonde matrix
  PROCEDURE, PASS(obj) :: Initiate3 => obj_Initiate3
  !! Initiate the i-th polynomial from the LU factors of a
  !! Vandermonde matrix
  GENERIC, PUBLIC :: Initiate => Initiate1, Initiate2, Initiate3
  !! Initiate a Lagrange polynomial
  FINAL :: obj_Final
  !! Finalizer
END TYPE Lagrange1D_

PUBLIC :: Lagrange1D_

!----------------------------------------------------------------------------
!                                              Lagrange1DPointer_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Pointer wrapper of `Lagrange1D_`
!
! Use this type to build arrays of pointers to `Lagrange1D_` objects.
! The component `ptr` is `NULL()` until you point it at an object.

TYPE :: Lagrange1DPointer_
  CLASS(Lagrange1D_), POINTER :: ptr => NULL()
  !! pointer to a `Lagrange1D_` object
END TYPE Lagrange1DPointer_

PUBLIC :: Lagrange1DPointer_

!----------------------------------------------------------------------------
!                                                  Final@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-07-28
! summary: Finalizer of `Lagrange1D_`
!
! The compiler calls this routine when a `Lagrange1D_` object goes out
! of scope. It frees the memory held by `obj`.

INTERFACE
  MODULE SUBROUTINE obj_Final(obj)
    TYPE(Lagrange1D_), INTENT(INOUT) :: obj
    !! the polynomial to finalize
  END SUBROUTINE obj_Final
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Initiate@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-27
! summary: Initiate the i-th Lagrange polynomial from its points
!
! Builds the i-th Lagrange polynomial of the points `x`. The polynomial
! is 1 at `x(i)` and 0 at every other point of `x`. The order is
! `SIZE(x) - 1`.
!
! The routine computes the coefficients of the polynomial in the
! monomial basis. It replaces any previous content of `obj`.
!
! Examples
!
! - [test 1](|classes|Lagrange1D/examples/Initiate_test_1.F90)
!
! See also: [[Lagrange1D_:Initiate2]], [[Lagrange1D_:Initiate3]]

INTERFACE
  MODULE SUBROUTINE obj_Initiate1(obj, i, x, varname)
    CLASS(Lagrange1D_), INTENT(INOUT) :: obj
    !! the Lagrange polynomial
    INTEGER(I4B), INTENT(IN) :: i
    !! index of the Lagrange polynomial, 1 <= i <= SIZE(x)
    REAL(DFP), INTENT(IN) :: x(:)
    !! interpolation points, order = SIZE(x) - 1
    CHARACTER(*), INTENT(IN) :: varname
    !! name of the variable of the polynomial, for example "x"
  END SUBROUTINE obj_Initiate1
END INTERFACE

!----------------------------------------------------------------------------
!                                                         Initiate@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-27
! summary: Initiate the i-th Lagrange polynomial from a Vandermonde matrix
!
! Builds the i-th Lagrange polynomial from the Vandermonde matrix `v` of
! the interpolation points. The order is `SIZE(v, 1) - 1`.
!
! The routine does not change `v`. It uses a copy of `v` internally.
! Use [[Lagrange1D_:Initiate3]] to reuse the LU factors of `v` for
! several polynomials.
!
! Examples
!
! - [test 1](|classes|Lagrange1D/examples/Initiate_test_2.F90)
!
! See also: [[Lagrange1D_:Initiate1]], [[Lagrange1D_:Initiate3]]

INTERFACE
  MODULE SUBROUTINE obj_Initiate2(obj, i, v, varname)
    CLASS(Lagrange1D_), INTENT(INOUT) :: obj
    !! the Lagrange polynomial
    INTEGER(I4B), INTENT(IN) :: i
    !! index of the Lagrange polynomial, 1 <= i <= SIZE(v, 1)
    REAL(DFP), INTENT(IN) :: v(:, :)
    !! Vandermonde matrix of the interpolation points, square
    CHARACTER(*), INTENT(IN) :: varname
    !! name of the variable of the polynomial, for example "x"
  END SUBROUTINE obj_Initiate2
END INTERFACE

!----------------------------------------------------------------------------
!                                                       Initiate@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-27
! summary: Initiate the i-th Lagrange polynomial from LU factors
!
! Builds the i-th Lagrange polynomial from the LU decomposition of the
! Vandermonde matrix of the interpolation points. The order is
! `SIZE(v, 1) - 1`.
!
! Compute the LU factors once and call this routine for each `i`. This
! is faster than [[Lagrange1D_:Initiate2]] when you need several
! polynomials.
!
! @note
! `v` and `ipiv` must come from the same LU decomposition. Use the
! `GetLU` method to get them.
! @endnote
!
! Examples
!
! - [test 1](|classes|Lagrange1D/examples/Initiate_test_3.F90)
!
! See also: [[Lagrange1D_:Initiate1]], [[Lagrange1D_:Initiate2]]

INTERFACE
  MODULE SUBROUTINE obj_Initiate3(obj, i, v, ipiv, varname)
    CLASS(Lagrange1D_), INTENT(INOUT) :: obj
    !! the Lagrange polynomial
    INTEGER(I4B), INTENT(IN) :: i
    !! index of the Lagrange polynomial, 1 <= i <= SIZE(v, 1)
    REAL(DFP), INTENT(INOUT) :: v(:, :)
    !! LU decomposition of the Vandermonde matrix, square
    INTEGER(I4B), INTENT(IN) :: ipiv(:)
    !! pivot indices of the LU decomposition, SIZE(ipiv) = SIZE(v, 1)
    CHARACTER(*), INTENT(IN) :: varname
    !! name of the variable of the polynomial, for example "x"
  END SUBROUTINE obj_Initiate3
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Initiate@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-27
! summary: Initiate all Lagrange polynomials of a set of points
!
! Builds one Lagrange polynomial for each point of `x`. Entry `obj(i)`
! is 1 at `x(i)` and 0 at every other point. The order is `SIZE(x) - 1`.
!
! This routine is not a type-bound procedure. The function
! [[obj_Lagrange1D4]] calls it.
!
! @note
! `obj` must have `SIZE(x)` entries.
! @endnote
!
! Examples
!
! - [test 2](|classes|Lagrange1D/examples/Lagrange1D_test_2.F90)
!   through `Lagrange1D(x, order, varname)`
!
! See also: [[Lagrange1D_:Initiate1]]

INTERFACE
  MODULE SUBROUTINE obj_Initiate4(obj, x, varname)
    CLASS(Lagrange1D_), INTENT(OUT) :: obj(:)
    !! the Lagrange polynomials, SIZE(obj) = SIZE(x)
    REAL(DFP), INTENT(IN) :: x(:)
    !! interpolation points, order = SIZE(x) - 1
    CHARACTER(*), INTENT(IN) :: varname
    !! name of the variable of the polynomials, for example "x"
  END SUBROUTINE obj_Initiate4
END INTERFACE

!----------------------------------------------------------------------------
!                                             Lagrange1D@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Returns the i-th Lagrange polynomial of a set of points
!
! Returns the i-th Lagrange polynomial of the points `x`. It is 1 at
! `x(i)` and 0 at every other point. Call it through the generic name
! `Lagrange1D`.
!
! @note
! `order` must equal `SIZE(x) - 1`. Debug builds check it.
! @endnote
!
! Changes:
!   - 2026-12-16: Debug builds check `order`
!
! Returns:
!   ans : `Lagrange1D_` - the i-th Lagrange polynomial
!
! Examples
!
! - [test 1](|classes|Lagrange1D/examples/Lagrange1D_test_1.F90)
! - [test 2](|classes|Lagrange1D/examples/Lagrange1D_test_3.F90)
!
! See also: [[Lagrange1D_:Initiate1]]

INTERFACE
  MODULE FUNCTION obj_Lagrange1D1(i, x, order, varname) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: i
    !! index of the Lagrange polynomial, 1 <= i <= SIZE(x)
    REAL(DFP), INTENT(IN) :: x(:)
    !! interpolation points
    INTEGER(I4B), INTENT(IN) :: order
    !! order of the polynomial, number of points minus 1
    CHARACTER(*), INTENT(IN) :: varname
    !! name of the variable of the polynomial, for example "x"
    TYPE(Lagrange1D_) :: ans
    !! the i-th Lagrange polynomial
  END FUNCTION obj_Lagrange1D1
END INTERFACE

INTERFACE Lagrange1D
  MODULE PROCEDURE obj_Lagrange1D1
END INTERFACE Lagrange1D

PUBLIC :: Lagrange1D

!----------------------------------------------------------------------------
!                                              Lagrange1D@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Returns the i-th Lagrange polynomial from a Vandermonde matrix
!
! Returns the i-th Lagrange polynomial built from the Vandermonde matrix
! `v` of the interpolation points. Call it through the generic name
! `Lagrange1D`.
!
! @note
! `order` must equal `SIZE(v, 1) - 1`. Debug builds check it.
! @endnote
!
! Changes:
!   - 2026-12-16: Debug builds check `order`
!
! Returns:
!   ans : `Lagrange1D_` - the i-th Lagrange polynomial
!
! Examples
!
! - [test 1](|classes|Lagrange1D/examples/Lagrange1D_test_1.F90)
! - [test 2](|classes|Lagrange1D/examples/Lagrange1D_test_3.F90)
!
! See also: [[Lagrange1D_:Initiate2]]

INTERFACE
  MODULE FUNCTION obj_Lagrange1D2(i, v, order, varname) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: i
    !! index of the Lagrange polynomial, 1 <= i <= SIZE(v, 1)
    REAL(DFP), INTENT(IN) :: v(:, :)
    !! Vandermonde matrix of the interpolation points, square
    INTEGER(I4B), INTENT(IN) :: order
    !! order of the polynomial, number of points minus 1
    CHARACTER(*), INTENT(IN) :: varname
    !! name of the variable of the polynomial, for example "x"
    TYPE(Lagrange1D_) :: ans
    !! the i-th Lagrange polynomial
  END FUNCTION obj_Lagrange1D2
END INTERFACE

INTERFACE Lagrange1D
  MODULE PROCEDURE obj_Lagrange1D2
END INTERFACE Lagrange1D

!----------------------------------------------------------------------------
!                                   Lagrange1D@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Returns the i-th Lagrange polynomial from LU factors
!
! Returns the i-th Lagrange polynomial built from the LU decomposition
! of the Vandermonde matrix of the interpolation points. Call it
! through the generic name `Lagrange1D`.
!
! @note
! `order` must equal `SIZE(v, 1) - 1`. Debug builds check it.
! @endnote
!
! @note
! `v` and `ipiv` must come from the same LU decomposition. Use the
! `GetLU` method to get them.
! @endnote
!
! Changes:
!   - 2026-12-16: Debug builds check `order`
!
! Returns:
!   ans : `Lagrange1D_` - the i-th Lagrange polynomial
!
! Examples
!
! - [test 1](|classes|Lagrange1D/examples/Lagrange1D_test_1.F90)
! - [test 2](|classes|Lagrange1D/examples/Lagrange1D_test_3.F90)
!
! See also: [[Lagrange1D_:Initiate3]]

INTERFACE
  MODULE FUNCTION obj_Lagrange1D3(i, v, order, ipiv, varname) &
    & RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: i
    !! index of the Lagrange polynomial, 1 <= i <= SIZE(v, 1)
    REAL(DFP), INTENT(INOUT) :: v(:, :)
    !! LU decomposition of the Vandermonde matrix, square
    INTEGER(I4B), INTENT(IN) :: order
    !! order of the polynomial, number of points minus 1
    INTEGER(I4B), INTENT(IN) :: ipiv(:)
    !! pivot indices of the LU decomposition, SIZE(ipiv) = SIZE(v, 1)
    CHARACTER(*), INTENT(IN) :: varname
    !! name of the variable of the polynomial, for example "x"
    TYPE(Lagrange1D_) :: ans
    !! the i-th Lagrange polynomial
  END FUNCTION obj_Lagrange1D3
END INTERFACE

INTERFACE Lagrange1D
  MODULE PROCEDURE obj_Lagrange1D3
END INTERFACE Lagrange1D

!----------------------------------------------------------------------------
!                                             Lagrange1D@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Returns all Lagrange polynomials of a set of points
!
! Returns one Lagrange polynomial for each point in `x`. The i-th
! polynomial is 1 at `x(i)` and 0 at every other point. Call it through
! the generic name `Lagrange1D`.
!
! @note
! `order` must equal `SIZE(x) - 1`. Debug builds check it.
! @endnote
!
! Changes:
!   - 2026-12-16: Debug builds check `order`
!
! Returns:
!   ans : `Lagrange1D_` array of size `SIZE(x)` - the Lagrange polynomials
!
! Examples
!
! - [test 1](|classes|Lagrange1D/examples/Lagrange1D_test_2.F90)
! - [test 2](|classes|Lagrange1D/examples/Lagrange1D_test_3.F90)
!
! See also: [[obj_Initiate4]]

INTERFACE
  MODULE FUNCTION obj_Lagrange1D4(x, order, varname) RESULT(ans)
    REAL(DFP), INTENT(IN) :: x(:)
    !! interpolation points
    INTEGER(I4B), INTENT(IN) :: order
    !! order of the polynomials, number of points minus 1
    CHARACTER(*), INTENT(IN) :: varname
    !! name of the variable of the polynomials, for example "x"
    TYPE(Lagrange1D_) :: ans(SIZE(x))
    !! the Lagrange polynomials, one for each point
  END FUNCTION obj_Lagrange1D4
END INTERFACE

INTERFACE Lagrange1D
  MODULE PROCEDURE obj_Lagrange1D4
END INTERFACE Lagrange1D

!----------------------------------------------------------------------------
!                                     Lagrange1D_Pointer@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Returns a pointer to the i-th Lagrange polynomial of points
!
! Allocates a new `Lagrange1D_` and returns a pointer to it. The
! polynomial is the i-th Lagrange polynomial of the points `x`. It is 1
! at `x(i)` and 0 at every other point. Call it through the generic name
! `Lagrange1D_Pointer`.
!
! @note
! `order` must equal `SIZE(x) - 1`. Debug builds check it.
! @endnote
!
! @note
! The caller owns the pointer and must deallocate it.
! @endnote
!
! Changes:
!   - 2026-12-16: Debug builds check `order`
!
! Returns:
!   ans : `Lagrange1D_` pointer - the i-th Lagrange polynomial
!
! Examples
!
! - [test 1](|classes|Lagrange1D/examples/Lagrange1D_Pointer_test_1.F90)
! - [test 2](|classes|Lagrange1D/examples/Lagrange1D_Pointer_test_2.F90)
!
! See also: [[Lagrange1D_:Initiate1]]

INTERFACE
  MODULE FUNCTION obj_Lagrange1D_Pointer1(i, x, order, varname) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: i
    !! index of the Lagrange polynomial, 1 <= i <= SIZE(x)
    REAL(DFP), INTENT(IN) :: x(:)
    !! interpolation points
    INTEGER(I4B), INTENT(IN) :: order
    !! order of the polynomial, number of points minus 1
    CHARACTER(*), INTENT(IN) :: varname
    !! name of the variable of the polynomial, for example "x"
    CLASS(Lagrange1D_), POINTER :: ans
    !! pointer to the new i-th Lagrange polynomial
  END FUNCTION obj_Lagrange1D_Pointer1
END INTERFACE

INTERFACE Lagrange1D_Pointer
  MODULE PROCEDURE obj_Lagrange1D_Pointer1
END INTERFACE Lagrange1D_Pointer

PUBLIC :: Lagrange1D_Pointer

!----------------------------------------------------------------------------
!                                     Lagrange1D_Pointer@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Returns a pointer to the i-th Lagrange polynomial from a
!   Vandermonde matrix
!
! Allocates a new `Lagrange1D_` and returns a pointer to it. The
! polynomial is the i-th Lagrange polynomial built from the Vandermonde
! matrix `v` of the interpolation points. Call it through the generic
! name `Lagrange1D_Pointer`.
!
! @note
! `order` must equal `SIZE(v, 1) - 1`. Debug builds check it.
! @endnote
!
! @note
! The caller owns the pointer and must deallocate it.
! @endnote
!
! Changes:
!   - 2026-12-16: Debug builds check `order`
!
! Returns:
!   ans : `Lagrange1D_` pointer - the i-th Lagrange polynomial
!
! Examples
!
! - [test 1](|classes|Lagrange1D/examples/Lagrange1D_Pointer_test_1.F90)
! - [test 2](|classes|Lagrange1D/examples/Lagrange1D_Pointer_test_2.F90)
!
! See also: [[Lagrange1D_:Initiate2]]

INTERFACE
  MODULE FUNCTION obj_Lagrange1D_Pointer2(i, v, order, varname) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: i
    !! index of the Lagrange polynomial, 1 <= i <= SIZE(v, 1)
    REAL(DFP), INTENT(IN) :: v(:, :)
    !! Vandermonde matrix of the interpolation points, square
    INTEGER(I4B), INTENT(IN) :: order
    !! order of the polynomial, number of points minus 1
    CHARACTER(*), INTENT(IN) :: varname
    !! name of the variable of the polynomial, for example "x"
    CLASS(Lagrange1D_), POINTER :: ans
    !! pointer to the new i-th Lagrange polynomial
  END FUNCTION obj_Lagrange1D_Pointer2
END INTERFACE

INTERFACE Lagrange1D_Pointer
  MODULE PROCEDURE obj_Lagrange1D_Pointer2
END INTERFACE Lagrange1D_Pointer

!----------------------------------------------------------------------------
!                                     Lagrange1D_Pointer@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Returns a pointer to the i-th Lagrange polynomial from LU factors
!
! Allocates a new `Lagrange1D_` and returns a pointer to it. The
! polynomial is the i-th Lagrange polynomial. The routine builds it
! from the LU factors of the Vandermonde matrix of the points.
! Call it through the generic name `Lagrange1D_Pointer`.
!
! @note
! `order` must equal `SIZE(v, 1) - 1`. Debug builds check it.
! @endnote
!
! @note
! `v` and `ipiv` must come from the same LU decomposition. Use the
! `GetLU` method to get them.
! @endnote
!
! @note
! The caller owns the pointer and must deallocate it.
! @endnote
!
! Changes:
!   - 2026-12-16: Debug builds check `order`
!
! Returns:
!   ans : `Lagrange1D_` pointer - the i-th Lagrange polynomial
!
! Examples
!
! - [test 1](|classes|Lagrange1D/examples/Lagrange1D_Pointer_test_1.F90)
! - [test 2](|classes|Lagrange1D/examples/Lagrange1D_Pointer_test_2.F90)
!
! See also: [[Lagrange1D_:Initiate3]]

INTERFACE
  MODULE FUNCTION obj_Lagrange1D_Pointer3(i, v, order, ipiv, varname) &
    & RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: i
    !! index of the Lagrange polynomial, 1 <= i <= SIZE(v, 1)
    REAL(DFP), INTENT(INOUT) :: v(:, :)
    !! LU decomposition of the Vandermonde matrix, square
    INTEGER(I4B), INTENT(IN) :: order
    !! order of the polynomial, number of points minus 1
    INTEGER(I4B), INTENT(IN) :: ipiv(:)
    !! pivot indices of the LU decomposition, SIZE(ipiv) = SIZE(v, 1)
    CHARACTER(*), INTENT(IN) :: varname
    !! name of the variable of the polynomial, for example "x"
    CLASS(Lagrange1D_), POINTER :: ans
    !! pointer to the new i-th Lagrange polynomial
  END FUNCTION obj_Lagrange1D_Pointer3
END INTERFACE

INTERFACE Lagrange1D_Pointer
  MODULE PROCEDURE obj_Lagrange1D_Pointer3
END INTERFACE Lagrange1D_Pointer

END MODULE Lagrange1D_Class
