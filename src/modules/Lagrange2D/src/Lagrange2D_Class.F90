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

MODULE Lagrange2D_Class
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE Polynomial2D_Class, ONLY: Polynomial2D_
IMPLICIT NONE
PRIVATE

!----------------------------------------------------------------------------
!                                                               Lagrange2D_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-07-26
! summary: A Lagrange polynomial in two variables
!
! `Lagrange2D_` extends `Polynomial2D_`. It adds no components. It holds
! one Lagrange polynomial of a triangle or a quadrangle, stored as a
! 2D polynomial with coefficients and degrees.
!
! The `i`th polynomial is 1 at the `i`th interpolation point and 0 at
! the other points.
!
! Call `Initiate` to build the polynomial in place from the points, the
! Vandermonde matrix or its LU decomposition. The function `Lagrange2D`
! returns a new polynomial instead. All other methods come from
! `Polynomial2D_`.
!
! @note
! `Initiate` of `Polynomial2D_` is available too. It takes coefficients
! and degrees, and it does not build a Lagrange polynomial.
! @endnote
!
! Changes:
!   - 2026-12-16: `Initiate1`, `Initiate2` and `Initiate3` are public
!   - 2026-12-16: the generic `Initiate` includes these three routines
!
! Examples
!
! - [test 1](|classes|Lagrange2D/examples/Initiate1_test_1.F90)
!   `Initiate1`
! - [test 2](|classes|Lagrange2D/examples/Initiate2_test_1.F90)
!   `Initiate2`
! - [test 3](|classes|Lagrange2D/examples/Initiate3_test_1.F90)
!   `Initiate3`
! - [test 4](|classes|Lagrange2D/examples/Initiate_test_4.F90)
!   the generic `Initiate`
!
! See also: [[Polynomial2D_]], [[Lagrange2D]]

TYPE, EXTENDS(Polynomial2D_) :: Lagrange2D_
CONTAINS
  PRIVATE
  PROCEDURE, PUBLIC, PASS(obj) :: Initiate1 => obj_Initiate1
  !! Initiate from the interpolation points
  PROCEDURE, PUBLIC, PASS(obj) :: Initiate2 => obj_Initiate2
  !! Initiate from the Vandermonde matrix
  PROCEDURE, PUBLIC, PASS(obj) :: Initiate3 => obj_Initiate3
  !! Initiate from the LU decomposition of the Vandermonde matrix
  GENERIC, PUBLIC :: Initiate => Initiate1, Initiate2, Initiate3
  !! Initiate a Lagrange polynomial
  FINAL :: obj_Final
  !! Finalizer, it deallocates the object
END TYPE Lagrange2D_

PUBLIC :: Lagrange2D_

!----------------------------------------------------------------------------
!                                                        Lagrange2DPointer_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Wrapper of a pointer to `Lagrange2D_`
!
! Use this type to build arrays of pointers to `Lagrange2D_` objects.

TYPE :: Lagrange2DPointer_
  CLASS(Lagrange2D_), POINTER :: ptr => NULL()
  !! Pointer to a `Lagrange2D_` object, null by default
END TYPE Lagrange2DPointer_

PUBLIC :: Lagrange2DPointer_

!----------------------------------------------------------------------------
!                                                             Final@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-07-28
! summary: Finalizer of `Lagrange2D_`
!
! Fortran calls this routine when a `Lagrange2D_` object goes out of scope.
! It deallocates the object.

INTERFACE
  MODULE SUBROUTINE obj_Final(obj)
    TYPE(Lagrange2D_), INTENT(INOUT) :: obj
    !! The object to finalize
  END SUBROUTINE obj_Final
END INTERFACE

!----------------------------------------------------------------------------
!                                                        Lagrange2D@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Initiate the `i`th Lagrange polynomial from the points
!
! This routine sets `obj` to the `i`th Lagrange polynomial of the given
! order. The polynomial is 1 at point `i` of `xij` and 0 at the other
! points.
!
! The routine builds the Vandermonde matrix of the points and solves a
! linear system with LAPACK.
!
! @note
! The number of columns of `xij` must equal the number of terms of the
! polynomial space of `order` on `elemType`. The debug build raises an
! error if it does not.
! @endnote
!
! Changes:
!   - 2026-12-16: The type-bound procedure is public
!   - 2026-12-16: The debug build checks the number of points
!
! Examples
!
! - [test 1](|classes|Lagrange2D/examples/Initiate1_test_1.F90)
! - [test 2](|classes|Lagrange2D/examples/Initiate1_test_2.F90)
!
! See also: [[Lagrange2D]]

INTERFACE
  MODULE SUBROUTINE obj_Initiate1(obj, i, xij, order, &
    & varname1, varname2, elemType)
    CLASS(Lagrange2D_), INTENT(INOUT) :: obj
    !! the Lagrange polynomial to initiate
    INTEGER(I4B), INTENT(IN) :: i
    !! index of the polynomial, `1 <= i <= SIZE(xij, 2)`
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! interpolation points, one point per column
    INTEGER(I4B), INTENT(IN) :: order
    !! polynomial order
    CHARACTER(LEN=*), INTENT(IN) :: varname1
    !! name of the first variable, for example "x"
    CHARACTER(LEN=*), INTENT(IN) :: varname2
    !! name of the second variable, for example "y"
    INTEGER(I4B), INTENT(IN) :: elemType
    !! element type, `Triangle` or `Quadrangle`
  END SUBROUTINE obj_Initiate1
END INTERFACE

!----------------------------------------------------------------------------
!                                                        Lagrange2D@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Initiate the `i`th Lagrange polynomial from a Vandermonde matrix
!
! This routine sets `obj` to the `i`th Lagrange polynomial of the given
! order. The caller supplies the Vandermonde matrix of the interpolation
! points.
!
! The routine solves a linear system with LAPACK. It works on a copy of
! `v`, so `v` does not change.
!
! @note
! `isVandermonde` tells this routine apart from `Initiate1`. The
! routine ignores its value. It always reads `v` as a Vandermonde
! matrix, also when you pass `.FALSE.`.
! @endnote
!
! Changes:
!   - 2026-12-16: The type-bound procedure is public
!
! Examples
!
! - [test 1](|classes|Lagrange2D/examples/Initiate2_test_1.F90)
!
! See also: [[Lagrange2D]]

INTERFACE
  MODULE SUBROUTINE obj_Initiate2(obj, i, v, order, varname1, varname2, &
    & elemType, isVandermonde)
    CLASS(Lagrange2D_), INTENT(INOUT) :: obj
    !! the Lagrange polynomial to initiate
    INTEGER(I4B), INTENT(IN) :: i
    !! index of the polynomial, `1 <= i <= SIZE(v, 1)`
    REAL(DFP), INTENT(IN) :: v(:, :)
    !! Vandermonde matrix of the interpolation points
    INTEGER(I4B), INTENT(IN) :: order
    !! polynomial order
    CHARACTER(LEN=*), INTENT(IN) :: varname1
    !! name of the first variable, for example "x"
    CHARACTER(LEN=*), INTENT(IN) :: varname2
    !! name of the second variable, for example "y"
    INTEGER(I4B), INTENT(IN) :: elemType
    !! element type, `Triangle` or `Quadrangle`
    LOGICAL(LGT), INTENT(IN) :: isVandermonde
    !! tells the overloads apart; the routine ignores its value
  END SUBROUTINE obj_Initiate2
END INTERFACE

!----------------------------------------------------------------------------
!                                                        Lagrange2D@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Initiate the `i`th Lagrange polynomial from an LU decomposition
!
! This routine sets `obj` to the `i`th Lagrange polynomial of the given
! order. The caller supplies the LU decomposition of the Vandermonde
! matrix and the pivot indices.
!
! Use this routine to build several polynomials on the same points. Compute
! the decomposition once and reuse it.
!
! Changes:
!   - 2026-12-16: The type-bound procedure is public
!
! Examples
!
! - [test 1](|classes|Lagrange2D/examples/Initiate3_test_1.F90)
!
! See also: [[Lagrange2D]]

INTERFACE
  MODULE SUBROUTINE obj_Initiate3(obj, i, v, ipiv, order, varname1, &
    & varname2, elemType)
    CLASS(Lagrange2D_), INTENT(INOUT) :: obj
    !! the Lagrange polynomial to initiate
    INTEGER(I4B), INTENT(IN) :: i
    !! index of the polynomial, `1 <= i <= SIZE(v, 1)`
    REAL(DFP), INTENT(INOUT) :: v(:, :)
    !! LU decomposition of the Vandermonde matrix
    INTEGER(I4B), INTENT(IN) :: ipiv(:)
    !! pivot indices from the LU decomposition, `SIZE(ipiv) = SIZE(v, 1)`
    INTEGER(I4B), INTENT(IN) :: order
    !! polynomial order
    CHARACTER(LEN=*), INTENT(IN) :: varname1
    !! name of the first variable, for example "x"
    CHARACTER(LEN=*), INTENT(IN) :: varname2
    !! name of the second variable, for example "y"
    INTEGER(I4B), INTENT(IN) :: elemType
    !! element type, `Triangle` or `Quadrangle`
  END SUBROUTINE obj_Initiate3
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Initiate@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-18
! summary: Initiate all Lagrange polynomials of an element
!
! This routine sets every entry of `obj` to one Lagrange polynomial.
! Entry `ii` is 1 at point `ii` of `xij` and 0 at the other points.
!
! It is not a type-bound procedure. The function `Lagrange2D` calls it.
!
! @note
! `obj` must have `SIZE(xij, 2)` entries.
! @endnote
!
! @note
! The number of columns of `xij` must equal the number of terms of the
! polynomial space of `order` on `elemType`. The debug build raises an
! error if it does not.
! @endnote
!
! Changes:
!   - 2026-12-16: `obj` is an assumed-shape array
!   - 2026-12-16: The debug build checks the number of points
!
! See also: [[Lagrange2D]]

INTERFACE
  MODULE SUBROUTINE obj_Initiate4(obj, xij, order, varname1, varname2, &
    & elemType)
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! interpolation points, one point per column
    TYPE(Lagrange2D_), INTENT(INOUT) :: obj(:)
    !! the Lagrange polynomials, one per interpolation point
    INTEGER(I4B), INTENT(IN) :: order
    !! polynomial order
    CHARACTER(LEN=*), INTENT(IN) :: varname1
    !! name of the first variable, for example "x"
    CHARACTER(LEN=*), INTENT(IN) :: varname2
    !! name of the second variable, for example "y"
    INTEGER(I4B), INTENT(IN) :: elemType
    !! element type, `Triangle` or `Quadrangle`
  END SUBROUTINE obj_Initiate4
END INTERFACE

!----------------------------------------------------------------------------
!                                                        Lagrange2D@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Construct the `i`th Lagrange polynomial from the points
!
! This function returns the `i`th Lagrange polynomial. It is 1 at point
! `i` of `xij` and 0 at the other points.
!
! The function builds the Vandermonde matrix of the points and solves a
! linear system with LAPACK.
!
! Examples
!
! - [test 1](|classes|Lagrange2D/examples/Lagrange2D_test_1.F90)
!
! See also: [[Lagrange2D_:Initiate1]]

INTERFACE
  MODULE FUNCTION obj_Lagrange2D1(i, xij, order, varname1, varname2, &
    & elemType) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: i
    !! index of the polynomial, `1 <= i <= SIZE(xij, 2)`
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! interpolation points, one point per column
    INTEGER(I4B), INTENT(IN) :: order
    !! polynomial order
    CHARACTER(LEN=*), INTENT(IN) :: varname1
    !! name of the first variable, for example "x"
    CHARACTER(LEN=*), INTENT(IN) :: varname2
    !! name of the second variable, for example "y"
    INTEGER(I4B), INTENT(IN) :: elemType
    !! element type, `Triangle` or `Quadrangle`
    TYPE(Lagrange2D_) :: ans
    !! the `i`th Lagrange polynomial
  END FUNCTION obj_Lagrange2D1
END INTERFACE

INTERFACE Lagrange2D
  MODULE PROCEDURE obj_Lagrange2D1
END INTERFACE Lagrange2D

PUBLIC :: Lagrange2D

!----------------------------------------------------------------------------
!                                                         Lagrange2D@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Construct the `i`th Lagrange polynomial from a Vandermonde matrix
!
! This function returns the `i`th Lagrange polynomial. The caller
! supplies the Vandermonde matrix of the interpolation points.
!
! The function solves a linear system with LAPACK. It works on a copy
! of `v`, so `v` does not change.
!
! @note
! `isVandermonde` tells this function apart from `obj_Lagrange2D1`.
! The function ignores its value. It always reads `v` as a Vandermonde
! matrix, also when you pass `.FALSE.`.
! @endnote
!
! Examples
!
! - [test 1](|classes|Lagrange2D/examples/Lagrange2D_test_1.F90)
!
! See also: [[Lagrange2D_:Initiate2]]

INTERFACE
  MODULE FUNCTION obj_Lagrange2D2(i, v, order, varname1, varname2, &
    & elemType, isVandermonde) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: i
    !! index of the polynomial, `1 <= i <= SIZE(v, 1)`
    REAL(DFP), INTENT(IN) :: v(:, :)
    !! Vandermonde matrix of the interpolation points
    INTEGER(I4B), INTENT(IN) :: order
    !! polynomial order
    CHARACTER(LEN=*), INTENT(IN) :: varname1
    !! name of the first variable, for example "x"
    CHARACTER(LEN=*), INTENT(IN) :: varname2
    !! name of the second variable, for example "y"
    INTEGER(I4B), INTENT(IN) :: elemType
    !! element type, `Triangle` or `Quadrangle`
    LOGICAL(LGT), INTENT(IN) :: isVandermonde
    !! tells the overloads apart; the routine ignores its value
    TYPE(Lagrange2D_) :: ans
    !! the `i`th Lagrange polynomial
  END FUNCTION obj_Lagrange2D2
END INTERFACE

INTERFACE Lagrange2D
  MODULE PROCEDURE obj_Lagrange2D2
END INTERFACE Lagrange2D

!----------------------------------------------------------------------------
!                                                         Lagrange2D@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Construct the `i`th Lagrange polynomial from an LU decomposition
!
! This function returns the `i`th Lagrange polynomial. The caller
! supplies the LU decomposition of the Vandermonde matrix and the pivot
! indices.
!
! Compute the decomposition once with the `GetLU` method. Then reuse it
! to build all polynomials on the same points.
!
! Examples
!
! - [test 1](|classes|Lagrange2D/examples/Lagrange2D_test_1.F90)
!
! See also: [[Lagrange2D_:Initiate3]]

INTERFACE
  MODULE FUNCTION obj_Lagrange2D3(i, v, order, ipiv, varname1, &
    & varname2, elemType) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: i
    !! index of the polynomial, `1 <= i <= SIZE(v, 1)`
    REAL(DFP), INTENT(INOUT) :: v(:, :)
    !! LU decomposition of the Vandermonde matrix
    INTEGER(I4B), INTENT(IN) :: order
    !! polynomial order
    INTEGER(I4B), INTENT(IN) :: ipiv(:)
    !! pivot indices from the LU decomposition, `SIZE(ipiv) = SIZE(v, 1)`
    CHARACTER(LEN=*), INTENT(IN) :: varname1
    !! name of the first variable, for example "x"
    CHARACTER(LEN=*), INTENT(IN) :: varname2
    !! name of the second variable, for example "y"
    INTEGER(I4B), INTENT(IN) :: elemType
    !! element type, `Triangle` or `Quadrangle`
    TYPE(Lagrange2D_) :: ans
    !! the `i`th Lagrange polynomial
  END FUNCTION obj_Lagrange2D3
END INTERFACE

INTERFACE Lagrange2D
  MODULE PROCEDURE obj_Lagrange2D3
END INTERFACE Lagrange2D

!----------------------------------------------------------------------------
!                                                        Lagrange2D@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Construct all Lagrange polynomials of an element
!
! This function returns all Lagrange polynomials of the element in one
! array. Entry `i` is 1 at point `i` of `xij` and 0 at the other points.
!
! The function builds the Vandermonde matrix of the points and solves a
! linear system with LAPACK.
!
! @note
! The number of columns of `xij` must equal the number of terms of the
! polynomial space of `order` on `elemType`. The debug build raises an
! error if it does not.
! @endnote
!
! Changes:
!   - 2026-12-16: The result is an allocatable array
!   - 2026-12-16: The debug build checks the number of points
!
! Examples
!
! - [test 2](|classes|Lagrange2D/examples/Lagrange2D_test_2.F90)
! - [test 3](|classes|Lagrange2D/examples/Lagrange2D_test_3.F90)
!
! See also: [[obj_Lagrange2D1]]

INTERFACE
  MODULE FUNCTION obj_Lagrange2D4(xij, order, varname1, varname2, elemType) &
    & RESULT(ans)
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! interpolation points, one point per column
    INTEGER(I4B), INTENT(IN) :: order
    !! polynomial order
    CHARACTER(LEN=*), INTENT(IN) :: varname1
    !! name of the first variable, for example "x"
    CHARACTER(LEN=*), INTENT(IN) :: varname2
    !! name of the second variable, for example "y"
    INTEGER(I4B), INTENT(IN) :: elemType
    !! element type, `Triangle` or `Quadrangle`
    TYPE(Lagrange2D_), ALLOCATABLE :: ans(:)
    !! the Lagrange polynomials, one per point, `SIZE(ans) = SIZE(xij, 2)`
  END FUNCTION obj_Lagrange2D4
END INTERFACE

INTERFACE Lagrange2D
  MODULE PROCEDURE obj_Lagrange2D4
END INTERFACE Lagrange2D

!----------------------------------------------------------------------------
!                                                Lagrange2D_Pointer@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Return a pointer to the `i`th Lagrange polynomial
!
! This function allocates a new `Lagrange2D_` and returns a pointer to
! it. The polynomial is 1 at point `i` of `xij` and 0 at the other points.
!
! The function builds the Vandermonde matrix of the points and solves a
! linear system with LAPACK.
!
! @note
! The caller owns the returned pointer. Deallocate it when done.
! @endnote
!
! Examples
!
! - [test 1](|classes|Lagrange2D/examples/Lagrange2D_Pointer_test_1.F90)
!
! See also: [[obj_Lagrange2D1]]

INTERFACE
  MODULE FUNCTION obj_Lagrange2D_Pointer1(i, xij, order, varname1, varname2, &
    & elemType) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: i
    !! index of the polynomial, `1 <= i <= SIZE(xij, 2)`
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! interpolation points, one point per column
    INTEGER(I4B), INTENT(IN) :: order
    !! polynomial order
    CHARACTER(LEN=*), INTENT(IN) :: varname1
    !! name of the first variable, for example "x"
    CHARACTER(LEN=*), INTENT(IN) :: varname2
    !! name of the second variable, for example "y"
    INTEGER(I4B), INTENT(IN) :: elemType
    !! element type, `Triangle` or `Quadrangle`
    CLASS(Lagrange2D_), POINTER :: ans
    !! pointer to the `i`th Lagrange polynomial
  END FUNCTION obj_Lagrange2D_Pointer1
END INTERFACE

INTERFACE Lagrange2D_Pointer
  MODULE PROCEDURE obj_Lagrange2D_Pointer1
END INTERFACE Lagrange2D_Pointer

PUBLIC :: Lagrange2D_Pointer

!----------------------------------------------------------------------------
!                                                Lagrange2D_Pointer@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Return a pointer to the `i`th Lagrange polynomial from a
!   Vandermonde matrix
!
! This function allocates a new `Lagrange2D_` and returns a pointer to
! it. You pass the Vandermonde matrix of the interpolation points in `v`.
! The function copies `v` and solves a linear system with LAPACK.
!
! @note
! `isVandermonde` tells this function apart from `obj_Lagrange2D_Pointer1`.
! The function ignores its value. It always reads `v` as a Vandermonde
! matrix, also when you pass `.FALSE.`.
! @endnote
!
! @note
! The caller owns the returned pointer. Deallocate it when done.
! @endnote
!
! Examples
!
! - [test 1](|classes|Lagrange2D/examples/Lagrange2D_Pointer_test_1.F90)
!
! See also: [[obj_Lagrange2D_Pointer1]]

INTERFACE
  MODULE FUNCTION obj_Lagrange2D_Pointer2(i, v, order, varname1, varname2, &
    & elemType, isVandermonde) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: i
    !! index of the polynomial, `1 <= i <= SIZE(v, 1)`
    REAL(DFP), INTENT(IN) :: v(:, :)
    !! Vandermonde matrix of the interpolation points
    INTEGER(I4B), INTENT(IN) :: order
    !! polynomial order
    CHARACTER(LEN=*), INTENT(IN) :: varname1
    !! name of the first variable, for example "x"
    CHARACTER(LEN=*), INTENT(IN) :: varname2
    !! name of the second variable, for example "y"
    INTEGER(I4B), INTENT(IN) :: elemType
    !! element type, `Triangle` or `Quadrangle`
    LOGICAL(LGT), INTENT(IN) :: isVandermonde
    !! tells the overloads apart; the routine ignores its value
    CLASS(Lagrange2D_), POINTER :: ans
    !! pointer to the `i`th Lagrange polynomial
  END FUNCTION obj_Lagrange2D_Pointer2
END INTERFACE

INTERFACE Lagrange2D_Pointer
  MODULE PROCEDURE obj_Lagrange2D_Pointer2
END INTERFACE Lagrange2D_Pointer

!----------------------------------------------------------------------------
!                                                Lagrange2D_Pointer@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Return a pointer to the `i`th Lagrange polynomial from an LU
!   decomposition
!
! This function allocates a new `Lagrange2D_` and returns a pointer to
! it. You pass the LU decomposition of the Vandermonde matrix in `v` and
! the pivot indices in `ipiv`. Call `GetLU` to compute both.
!
! The function then solves the linear system with LAPACK.
!
! @note
! The caller owns the returned pointer. Deallocate it when done.
! @endnote
!
! Examples
!
! - [test 1](|classes|Lagrange2D/examples/Lagrange2D_Pointer_test_1.F90)
!
! See also: [[obj_Lagrange2D_Pointer1]]

INTERFACE
  MODULE FUNCTION obj_Lagrange2D_Pointer3(i, v, order, ipiv, varname1, &
    & varname2, elemType) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: i
    !! index of the polynomial, `1 <= i <= SIZE(v, 1)`
    REAL(DFP), INTENT(INOUT) :: v(:, :)
    !! LU decomposition of the Vandermonde matrix
    INTEGER(I4B), INTENT(IN) :: order
    !! polynomial order
    INTEGER(I4B), INTENT(IN) :: ipiv(:)
    !! pivot indices from the LU decomposition
    CHARACTER(LEN=*), INTENT(IN) :: varname1
    !! name of the first variable, for example "x"
    CHARACTER(LEN=*), INTENT(IN) :: varname2
    !! name of the second variable, for example "y"
    INTEGER(I4B), INTENT(IN) :: elemType
    !! element type, `Triangle` or `Quadrangle`
    CLASS(Lagrange2D_), POINTER :: ans
    !! pointer to the `i`th Lagrange polynomial
  END FUNCTION obj_Lagrange2D_Pointer3
END INTERFACE

INTERFACE Lagrange2D_Pointer
  MODULE PROCEDURE obj_Lagrange2D_Pointer3
END INTERFACE Lagrange2D_Pointer

END MODULE Lagrange2D_Class
