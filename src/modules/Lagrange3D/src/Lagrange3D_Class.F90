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

MODULE Lagrange3D_Class
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE Polynomial3D_Class, ONLY: Polynomial3D_
IMPLICIT NONE
PRIVATE

!----------------------------------------------------------------------------
!                                                               Lagrange3D_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-07-26
! summary: A Lagrange polynomial in three variables
!
! `Lagrange3D_` extends `Polynomial3D_`. It holds one Lagrange
! polynomial of a given order on a 3D element.
! The polynomial is 1 at one interpolation point and 0 at the others.
!
! The type adds no components. It stores its coefficients, degrees and
! variable names in the components of `Polynomial3D_`.
! Use `Initiate` to build a polynomial from the points, the Vandermonde
! matrix or its LU decomposition.
! The function `Lagrange3D` returns a polynomial directly.
!
! @note
! `Initiate` of `Polynomial3D_` is available too. It takes coefficients
! and degrees, and it does not build a Lagrange polynomial.
! @endnote
!
! Changes:
!   - 2026-12-16: the generic `Initiate` includes `Initiate1`, `Initiate2`
!     and `Initiate3`
!   - 2026-12-16: `Initiate2` takes `isVandermonde`
!
! Examples
!
! - [test 1](|classes|Lagrange3D/examples/Initiate_test_4.F90)
!
! See also: [[Polynomial3D_]], [[Lagrange3D_:Initiate1]]

TYPE, EXTENDS(Polynomial3D_) :: Lagrange3D_
CONTAINS
  PROCEDURE, PASS(obj) :: Initiate1 => obj_Initiate1
  !! Initiate from the interpolation points
  PROCEDURE, PASS(obj) :: Initiate2 => obj_Initiate2
  !! Initiate from the Vandermonde matrix
  PROCEDURE, PASS(obj) :: Initiate3 => obj_Initiate3
  !! Initiate from the LU decomposition of the Vandermonde matrix
  GENERIC, PUBLIC :: Initiate => Initiate1, Initiate2, Initiate3
  !! Initiate a Lagrange polynomial
  FINAL :: obj_Final
  !! Finalizer
END TYPE Lagrange3D_

PUBLIC :: Lagrange3D_

!----------------------------------------------------------------------------
!                                                        Lagrange3DPointer_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Wrapper that holds a pointer to a `Lagrange3D_`
!
! Use it to build arrays of pointers to Lagrange polynomials.

TYPE :: Lagrange3DPointer_
  CLASS(Lagrange3D_), POINTER :: ptr => NULL()
  !! Pointer to a Lagrange polynomial, null by default
END TYPE Lagrange3DPointer_

PUBLIC :: Lagrange3DPointer_

!----------------------------------------------------------------------------
!                                                              Final@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-07-28
! summary: Finalizer of `Lagrange3D_`
!
! Fortran calls this routine when an object of type `Lagrange3D_` goes
! out of scope. It frees the memory held by `obj`.
!
! See also: [[Polynomial3D_:Deallocate]]

INTERFACE
  MODULE SUBROUTINE obj_Final(obj)
    TYPE(Lagrange3D_), INTENT(INOUT) :: obj
    !! the polynomial to free
  END SUBROUTINE obj_Final
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Initiate@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-27
! summary: Initiate a Lagrange polynomial from the interpolation points
!
! Sets `obj` to the `i`-th Lagrange polynomial of the points `xij`.
! The polynomial is 1 at point `i` and 0 at the other points.
!
! The routine builds the Vandermonde matrix of the points and solves
! a linear system for the coefficients.
!
! @note
! `SIZE(xij, 2)` must equal the number of points that `elemType` has at
! the given `order`. A debug build raises an error if it does not.
! @endnote
!
! See also: [[Lagrange3D_:Initiate2]], [[Lagrange3D_:Initiate3]]
!
! Examples
!
! - [test 1](|classes|Lagrange3D/examples/Initiate1_test_1.F90)
! - [test 2](|classes|Lagrange3D/examples/Initiate1_test_2.F90)

INTERFACE
  MODULE SUBROUTINE obj_Initiate1(obj, i, xij, order, varname1, varname2, &
    & varname3, elemType)
    CLASS(Lagrange3D_), INTENT(INOUT) :: obj
    !! the polynomial to set
    INTEGER(I4B), INTENT(IN) :: i
    !! index of the polynomial, that is, the index of the point where
    !! it is 1
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! interpolation points, `xij(:, j)` is point `j`, so
    !! `SIZE(xij, 1) = 3`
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
  END SUBROUTINE obj_Initiate1
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Initiate@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-27
! summary: Initiate a Lagrange polynomial from the Vandermonde matrix
!
! Sets `obj` to the `i`-th Lagrange polynomial.
! You give the Vandermonde matrix of the interpolation points.
! The routine works on a copy of `v`, so `v` does not change.
!
! See also: [[Lagrange3D_:Initiate1]], [[Lagrange3D_:Initiate3]]
!
! Examples
!
! - [test 1](|classes|Lagrange3D/examples/Initiate2_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_Initiate2(obj, i, v, order, varname1, varname2, &
    & varname3, elemType, isVandermonde)
    CLASS(Lagrange3D_), INTENT(INOUT) :: obj
    !! the polynomial to set
    INTEGER(I4B), INTENT(IN) :: i
    !! index of the polynomial, that is, the index of the point where
    !! it is 1
    REAL(DFP), INTENT(IN) :: v(:, :)
    !! Vandermonde matrix of the interpolation points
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
    LOGICAL(LGT), INTENT(IN) :: isVandermonde
    !! has no effect on the result, it tells this routine from
    !! `Initiate1` in the generic `Initiate`
  END SUBROUTINE obj_Initiate2
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Initiate@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-27
! summary: Initiate a Lagrange polynomial from an LU decomposition
!
! Sets `obj` to the `i`-th Lagrange polynomial.
! You give the LU decomposition of the Vandermonde matrix, and the
! pivot array `ipiv` from the same decomposition.
! This saves work when you build several polynomials from the same points.
!
! @note
! Get `v` and `ipiv` from `GetLU`.
! @endnote
!
! See also: [[Lagrange3D_:Initiate1]], [[Lagrange3D_:Initiate2]]
!
! Examples
!
! - [test 1](|classes|Lagrange3D/examples/Initiate3_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_Initiate3(obj, i, v, ipiv, order, varname1, &
    & varname2, varname3, elemType)
    CLASS(Lagrange3D_), INTENT(INOUT) :: obj
    !! the polynomial to set
    INTEGER(I4B), INTENT(IN) :: i
    !! index of the polynomial, that is, the index of the point where
    !! it is 1
    REAL(DFP), INTENT(INOUT) :: v(:, :)
    !! LU decomposition of the Vandermonde matrix
    INTEGER(I4B), INTENT(IN) :: ipiv(:)
    !! pivot array from the LU decomposition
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
  END SUBROUTINE obj_Initiate3
END INTERFACE

!----------------------------------------------------------------------------
!                                                         Initiate@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-18
! summary: Initiate the family of Lagrange polynomials of the points
!
! Sets `obj(j)` to the Lagrange polynomial that is 1 at point `j` and
! 0 at the other points. It does this for every point of `xij`.
!
! @note
! `SIZE(xij, 2)` must equal the number of points that `elemType` has at
! the given `order`. A debug build raises an error if it does not.
! @endnote
!
! @note
! `obj` must have `SIZE(xij, 2)` entries.
! @endnote
!
! Changes:
!   - 2026-12-22: `obj` is an assumed-shape array. Its size was read from
!     `xij` before gfortran had set it, so a debug build could stop.
!
! Examples
!
! - [test 1](|classes|Lagrange3D/examples/Lagrange3D_test_2.F90)
!
! See also: [[Lagrange3D_:Initiate1]]

INTERFACE
  MODULE SUBROUTINE obj_Initiate4(obj, xij, order, varname1, varname2, &
    & varname3, elemType)
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! interpolation points, `xij(:, j)` is point `j`, so
    !! `SIZE(xij, 1) = 3`
    TYPE(Lagrange3D_), INTENT(INOUT) :: obj(:)
    !! the polynomials to set, one for each point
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
  END SUBROUTINE obj_Initiate4
END INTERFACE

!----------------------------------------------------------------------------
!                                                         Lagrange3D@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Returns a Lagrange polynomial from the interpolation points
!
! Returns the `i`-th Lagrange polynomial of the points `xij`.
! It is 1 at point `i` and 0 at the other points.
! This function calls [[Lagrange3D_:Initiate1]].
!
! Returns:
!   ans : `Lagrange3D_` - the `i`-th Lagrange polynomial
!
! Examples
!
! - [test 1](|classes|Lagrange3D/examples/Lagrange3D_test_1.F90)
!
! See also: [[Lagrange3D_:Initiate1]]

INTERFACE
  MODULE FUNCTION obj_Lagrange3D1(i, xij, order, varname1, varname2, &
    & varname3, elemType) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: i
    !! index of the polynomial, that is, the index of the point where
    !! it is 1
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! interpolation points, `xij(:, j)` is point `j`, so
    !! `SIZE(xij, 1) = 3`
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
    TYPE(Lagrange3D_) :: ans
    !! the Lagrange polynomial
  END FUNCTION obj_Lagrange3D1
END INTERFACE

INTERFACE Lagrange3D
  MODULE PROCEDURE obj_Lagrange3D1
END INTERFACE Lagrange3D

PUBLIC :: Lagrange3D

!----------------------------------------------------------------------------
!                                                        Lagrange3D@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Returns a Lagrange polynomial from the Vandermonde matrix
!
! Returns the `i`-th Lagrange polynomial.
! You give the Vandermonde matrix of the interpolation points.
! The function works on a copy of `v`, so `v` does not change.
! It calls [[Lagrange3D_:Initiate2]].
!
! Returns:
!   ans : `Lagrange3D_` - the `i`-th Lagrange polynomial
!
! Examples
!
! - [test 1](|classes|Lagrange3D/examples/Lagrange3D_test_1.F90)
!
! See also: [[Lagrange3D_:Initiate2]]

INTERFACE
  MODULE FUNCTION obj_Lagrange3D2(i, v, order, varname1, varname2, &
    & varname3, elemType, isVandermonde) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: i
    !! index of the polynomial, that is, the index of the point where
    !! it is 1
    REAL(DFP), INTENT(IN) :: v(:, :)
    !! Vandermonde matrix of the interpolation points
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
    LOGICAL(LGT), INTENT(IN) :: isVandermonde
    !! has no effect on the result, it tells this function from
    !! the other functions of `Lagrange3D`
    TYPE(Lagrange3D_) :: ans
    !! the Lagrange polynomial
  END FUNCTION obj_Lagrange3D2
END INTERFACE

INTERFACE Lagrange3D
  MODULE PROCEDURE obj_Lagrange3D2
END INTERFACE Lagrange3D

!----------------------------------------------------------------------------
!                                                        Lagrange3D@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Returns a Lagrange polynomial from an LU decomposition
!
! Returns the `i`-th Lagrange polynomial.
! You give the LU decomposition of the Vandermonde matrix, and the
! pivot array `ipiv` from the same decomposition.
! It calls [[Lagrange3D_:Initiate3]].
!
! @note
! Get `v` and `ipiv` from `GetLU`.
! @endnote
!
! Returns:
!   ans : `Lagrange3D_` - the `i`-th Lagrange polynomial
!
! Examples
!
! - [test 1](|classes|Lagrange3D/examples/Lagrange3D_test_1.F90)
!
! See also: [[Lagrange3D_:Initiate3]]

INTERFACE
  MODULE FUNCTION obj_Lagrange3D3(i, v, order, ipiv, varname1, varname2, &
    & varname3, elemType) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: i
    !! index of the polynomial, that is, the index of the point where
    !! it is 1
    REAL(DFP), INTENT(INOUT) :: v(:, :)
    !! LU decomposition of the Vandermonde matrix
    INTEGER(I4B), INTENT(IN) :: order
    !! polynomial order
    INTEGER(I4B), INTENT(IN) :: ipiv(:)
    !! pivot array from the LU decomposition
    CHARACTER(LEN=*), INTENT(IN) :: varname1
    !! name of the first variable
    CHARACTER(LEN=*), INTENT(IN) :: varname2
    !! name of the second variable
    CHARACTER(LEN=*), INTENT(IN) :: varname3
    !! name of the third variable
    INTEGER(I4B), INTENT(IN) :: elemType
    !! element type, for example `Tetrahedron` or `Hexahedron`
    TYPE(Lagrange3D_) :: ans
    !! the Lagrange polynomial
  END FUNCTION obj_Lagrange3D3
END INTERFACE

INTERFACE Lagrange3D
  MODULE PROCEDURE obj_Lagrange3D3
END INTERFACE Lagrange3D

!----------------------------------------------------------------------------
!                                                        Lagrange3D@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Returns all Lagrange polynomials of the interpolation points
!
! Returns one Lagrange polynomial for each point of `xij`.
! The `i`-th polynomial is 1 at point `i` and 0 at the other points.
!
! Returns:
!   ans : array of `Lagrange3D_` - one polynomial per point,
!   `SIZE(ans) = SIZE(xij, 2)`
!
! Examples
!
! - [test 2](|classes|Lagrange3D/examples/Lagrange3D_test_2.F90)
!
! See also: [[obj_Initiate4]]

INTERFACE
  MODULE FUNCTION obj_Lagrange3D4(xij, order, varname1, varname2, &
    & varname3, elemType) RESULT(ans)
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! interpolation points, `xij(:, j)` is point `j`, so
    !! `SIZE(xij, 1) = 3`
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
    TYPE(Lagrange3D_), ALLOCATABLE :: ans(:)
    !! the Lagrange polynomials
  END FUNCTION obj_Lagrange3D4
END INTERFACE

INTERFACE Lagrange3D
  MODULE PROCEDURE obj_Lagrange3D4
END INTERFACE Lagrange3D

!----------------------------------------------------------------------------
!                                                Lagrange3D_Pointer@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Returns a pointer to a Lagrange polynomial from the
! interpolation points
!
! Allocates a new `Lagrange3D_` and returns a pointer to it.
! The polynomial is the `i`-th Lagrange polynomial of the points `xij`.
! It is 1 at point `i` and 0 at the other points.
! The caller must deallocate the pointer.
!
! Returns:
!   ans : `Lagrange3D_` pointer - the `i`-th Lagrange polynomial
!
! Examples
!
! - [test 1](|classes|Lagrange3D/examples/Lagrange3D_Pointer_test_1.F90)
!
! See also: [[Lagrange3D_:Initiate1]]

INTERFACE
  MODULE FUNCTION obj_Lagrange3D_Pointer1(i, xij, order, varname1, &
    & varname2, varname3, elemType) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: i
    !! index of the polynomial, that is, the index of the point where
    !! it is 1
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! interpolation points, `xij(:, j)` is point `j`, so
    !! `SIZE(xij, 1) = 3`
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
    CLASS(Lagrange3D_), POINTER :: ans
    !! pointer to the new Lagrange polynomial
  END FUNCTION obj_Lagrange3D_Pointer1
END INTERFACE

INTERFACE Lagrange3D_Pointer
  MODULE PROCEDURE obj_Lagrange3D_Pointer1
END INTERFACE Lagrange3D_Pointer

PUBLIC :: Lagrange3D_Pointer

!----------------------------------------------------------------------------
!                                              Lagrange3D_Pointer@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Returns a pointer to a Lagrange polynomial from the
! Vandermonde matrix
!
! Allocates a new `Lagrange3D_` and returns a pointer to it.
! The polynomial is the `i`-th Lagrange polynomial.
! You give the Vandermonde matrix of the interpolation points.
! The function works on a copy of `v`, so `v` does not change.
! The caller must deallocate the pointer.
!
! Returns:
!   ans : `Lagrange3D_` pointer - the `i`-th Lagrange polynomial
!
! Examples
!
! - [test 1](|classes|Lagrange3D/examples/Lagrange3D_Pointer_test_1.F90)
!
! See also: [[Lagrange3D_:Initiate2]]

INTERFACE
  MODULE FUNCTION obj_Lagrange3D_Pointer2(i, v, order, varname1, &
    & varname2, varname3, elemType, isVandermonde) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: i
    !! index of the polynomial, that is, the index of the point where
    !! it is 1
    REAL(DFP), INTENT(IN) :: v(:, :)
    !! Vandermonde matrix of the interpolation points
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
    LOGICAL(LGT), INTENT(IN) :: isVandermonde
    !! has no effect on the result, it tells this function from
    !! the other functions of `Lagrange3D_Pointer`
    CLASS(Lagrange3D_), POINTER :: ans
    !! pointer to the new Lagrange polynomial
  END FUNCTION obj_Lagrange3D_Pointer2
END INTERFACE

INTERFACE Lagrange3D_Pointer
  MODULE PROCEDURE obj_Lagrange3D_Pointer2
END INTERFACE Lagrange3D_Pointer

!----------------------------------------------------------------------------
!                                              Lagrange3D_Pointer@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Returns a pointer to a Lagrange polynomial from LU factors
!
! Allocates a new `Lagrange3D_` and returns a pointer to it.
! The polynomial is the `i`-th Lagrange polynomial.
! You give the LU decomposition of the Vandermonde matrix, and the
! pivot array `ipiv` from the same decomposition.
! The caller must deallocate the pointer.
!
! @note
! Get `v` and `ipiv` from `GetLU`.
! @endnote
!
! Returns:
!   ans : `Lagrange3D_` pointer - the `i`-th Lagrange polynomial
!
! Examples
!
! - [test 1](|classes|Lagrange3D/examples/Lagrange3D_Pointer_test_1.F90)
!
! See also: [[Lagrange3D_:Initiate3]]

INTERFACE
  MODULE FUNCTION obj_Lagrange3D_Pointer3(i, v, order, ipiv, varname1, &
    & varname2, varname3, elemType) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: i
    !! index of the polynomial, that is, the index of the point where
    !! it is 1
    REAL(DFP), INTENT(INOUT) :: v(:, :)
    !! LU decomposition of the Vandermonde matrix
    INTEGER(I4B), INTENT(IN) :: order
    !! polynomial order
    INTEGER(I4B), INTENT(IN) :: ipiv(:)
    !! pivot array from the LU decomposition
    CHARACTER(LEN=*), INTENT(IN) :: varname1
    !! name of the first variable
    CHARACTER(LEN=*), INTENT(IN) :: varname2
    !! name of the second variable
    CHARACTER(LEN=*), INTENT(IN) :: varname3
    !! name of the third variable
    INTEGER(I4B), INTENT(IN) :: elemType
    !! element type, for example `Tetrahedron` or `Hexahedron`
    CLASS(Lagrange3D_), POINTER :: ans
    !! pointer to the new Lagrange polynomial
  END FUNCTION obj_Lagrange3D_Pointer3
END INTERFACE

INTERFACE Lagrange3D_Pointer
  MODULE PROCEDURE obj_Lagrange3D_Pointer3
END INTERFACE Lagrange3D_Pointer

END MODULE Lagrange3D_Class
