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

MODULE Polynomial2D_Class
USE String_Class, ONLY: String
USE GlobalData
USE AbstractFunction_Class
USE Monomial2D_Class
IMPLICIT NONE
PRIVATE

!----------------------------------------------------------------------------
!                                                              Polynomial2D_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-07-26
! summary: Polynomial in two variables, stored as a sum of monomials
!
! `Polynomial2D_` extends `AbstractFunction2D_`. It stores a sum of
! terms. Each term has a coefficient and a power of `x` and of `y`.
!
! The type keeps three components.
!
! - `degree(:, :)` holds the powers of `x` and `y`, one row per term.
! - `coeff(:)` holds one coefficient per term.
! - `x(:)` holds one `Monomial2D_` per term.
!
! Call `Initiate` before any other method. `Initiate` sorts the terms
! and merges terms that have equal powers.
!
! Formula:
!   $$ p(x, y) = \sum_i c_i \, x^{a_i} y^{b_i} $$
!
! Here `c_i` is `coeff(i)`, `a_i` is `degree(i, 1)` and `b_i` is
! `degree(i, 2)`.
!
! Examples
!
! - [test 1](|classes|Polynomial2D/examples/Initiate_test_1.F90)
!   `Initiate`
! - [test 2](|classes|Polynomial2D/examples/EvalScalar_test_1.F90)
!   `EvalScalar`
!
! See also: [[Monomial2D_]]

TYPE, EXTENDS(AbstractFunction2D_) :: Polynomial2D_
  PRIVATE
  INTEGER(I4B), ALLOCATABLE :: degree(:, :)
    !! powers of `x` (column 1) and `y` (column 2), one row per term
  REAL(DFP), ALLOCATABLE :: coeff(:)
    !! coefficient of each term
  TYPE(Monomial2D_), ALLOCATABLE :: x(:)
    !! one monomial per term
CONTAINS
    !!
    !! @ConstructorMethods
    !!
  PROCEDURE, PUBLIC, PASS(obj) :: Initiate => func_Initiate
    !! Build the polynomial from coefficients and degrees
  PROCEDURE, PUBLIC, PASS(obj) :: DEALLOCATE => func_Deallocate
    !! Free the data of the polynomial
  FINAL :: func_Final
    !! Free the data when the object goes out of scope
    !!
    !! @GetMethods
    !!
  PROCEDURE, PUBLIC, PASS(obj) :: EvalScalar => func_EvalScalar
    !! Value of the polynomial at a point
  PROCEDURE, PUBLIC, PASS(obj) :: EvalGradient => func_EvalGradient
    !! Partial derivative of the polynomial at a point
  PROCEDURE, PUBLIC, PASS(obj) :: Grad => func_Grad
    !! Partial derivative as a new polynomial
  PROCEDURE, PUBLIC, PASS(obj) :: GetStringForUID => func_GetStringForUID
    !! String that identifies the polynomial
  PROCEDURE, PUBLIC, PASS(obj) :: GetDegree => func_GetDegree
    !! Powers of `x` and `y` of each term
  PROCEDURE, PUBLIC, PASS(obj) :: GetDisplayString => &
    & func_GetDisplayString
    !! Polynomial as a printable string
  PROCEDURE, PUBLIC, PASS(obj) :: GetCoeff => &
    & func_GetCoeff
    !! Coefficient of each term
  PROCEDURE, PUBLIC, PASS(obj) :: GetOrder => &
    & func_GetOrder
    !! Largest total degree of the terms
    !!
  GENERIC, PUBLIC :: OPERATOR(.Grad.) => Grad
    !! `obj .Grad. dim` calls `Grad`
    !!
    !! @IOMethods
    !!
  PROCEDURE, PUBLIC, PASS(obj) :: Display => func_Display
    !! Print the polynomial with a message
    !!
    !! @OperatorMethods
    !!
    !! OPERATOR(+)
    !!
  PROCEDURE, PUBLIC, PASS(obj1) :: AddObjObj => func_Add_obj_obj
    !! polynomial + polynomial
  PROCEDURE, PUBLIC, PASS(obj2) :: AddMonoObj => &
    & func_Add_mono_obj
    !! monomial + polynomial
  PROCEDURE, PUBLIC, PASS(obj1) :: AddObjMono => &
    & func_Add_obj_mono
    !! polynomial + monomial
  PROCEDURE, PUBLIC, PASS(obj1) :: AddObjInt8 => func_Add_obj_Int8
    !! polynomial + `Int8` integer
  PROCEDURE, PUBLIC, PASS(obj1) :: AddObjInt16 => func_Add_obj_Int16
    !! polynomial + `Int16` integer
  PROCEDURE, PUBLIC, PASS(obj1) :: AddObjInt32 => func_Add_obj_Int32
    !! polynomial + `Int32` integer
  PROCEDURE, PUBLIC, PASS(obj1) :: AddObjInt64 => func_Add_obj_Int64
    !! polynomial + `Int64` integer
  PROCEDURE, PUBLIC, PASS(obj1) :: AddObjReal32 => func_Add_obj_Real32
    !! polynomial + `Real32` number
  PROCEDURE, PUBLIC, PASS(obj1) :: AddObjReal64 => func_Add_obj_Real64
    !! polynomial + `Real64` number
  PROCEDURE, PUBLIC, PASS(obj2) :: AddInt8Obj => func_Add_Int8_obj
    !! `Int8` integer + polynomial
  PROCEDURE, PUBLIC, PASS(obj2) :: AddInt16Obj => func_Add_Int16_obj
    !! `Int16` integer + polynomial
  PROCEDURE, PUBLIC, PASS(obj2) :: AddInt32Obj => func_Add_Int32_obj
    !! `Int32` integer + polynomial
  PROCEDURE, PUBLIC, PASS(obj2) :: AddInt64Obj => func_Add_Int64_obj
    !! `Int64` integer + polynomial
  PROCEDURE, PUBLIC, PASS(obj2) :: AddReal32Obj => func_Add_Real32_obj
    !! `Real32` number + polynomial
  PROCEDURE, PUBLIC, PASS(obj2) :: AddReal64Obj => func_Add_Real64_obj
    !! `Real64` number + polynomial
    !!
  GENERIC, PUBLIC :: OPERATOR(+) => &
    & AddObjObj, AddObjMono, &
    & AddObjInt8, AddObjInt16, AddObjInt32, AddObjInt64, &
    & AddObjReal32, AddObjReal64, &
    & AddInt8Obj, AddInt16Obj, AddInt32Obj, AddInt64Obj, &
    & AddReal32Obj, AddReal64Obj
    !! `+` for polynomials, monomials and scalars
    !!
    !! OPERATOR(-)
    !!
  PROCEDURE, PUBLIC, PASS(obj1) :: SubtractObjObj => func_Subtract_obj_obj
    !! polynomial - polynomial
  PROCEDURE, PUBLIC, PASS(obj2) :: SubtractMonoObj => &
    & func_Subtract_mono_obj
    !! monomial - polynomial
  PROCEDURE, PUBLIC, PASS(obj1) :: SubtractObjMono => &
    & func_Subtract_obj_mono
    !! polynomial - monomial
  PROCEDURE, PUBLIC, PASS(obj1) :: SubtractObjInt8 => &
    & func_Subtract_obj_Int8
    !! polynomial - `Int8` integer
  PROCEDURE, PUBLIC, PASS(obj1) :: SubtractObjInt16 => &
    & func_Subtract_obj_Int16
    !! polynomial - `Int16` integer
  PROCEDURE, PUBLIC, PASS(obj1) :: SubtractObjInt32 => &
    & func_Subtract_obj_Int32
    !! polynomial - `Int32` integer
  PROCEDURE, PUBLIC, PASS(obj1) :: SubtractObjInt64 => &
    & func_Subtract_obj_Int64
    !! polynomial - `Int64` integer
  PROCEDURE, PUBLIC, PASS(obj1) :: SubtractObjReal32 => &
    & func_Subtract_obj_Real32
    !! polynomial - `Real32` number
  PROCEDURE, PUBLIC, PASS(obj1) :: SubtractObjReal64 => &
    & func_Subtract_obj_Real64
    !! polynomial - `Real64` number
  PROCEDURE, PUBLIC, PASS(obj2) :: SubtractInt8Obj => &
    & func_Subtract_Int8_obj
    !! `Int8` integer - polynomial
  PROCEDURE, PUBLIC, PASS(obj2) :: SubtractInt16Obj => &
    & func_Subtract_Int16_obj
    !! `Int16` integer - polynomial
  PROCEDURE, PUBLIC, PASS(obj2) :: SubtractInt32Obj => &
    & func_Subtract_Int32_obj
    !! `Int32` integer - polynomial
  PROCEDURE, PUBLIC, PASS(obj2) :: SubtractInt64Obj => &
    & func_Subtract_Int64_obj
    !! `Int64` integer - polynomial
  PROCEDURE, PUBLIC, PASS(obj2) :: SubtractReal32Obj => &
    & func_Subtract_Real32_obj
    !! `Real32` number - polynomial
  PROCEDURE, PUBLIC, PASS(obj2) :: SubtractReal64Obj => &
    & func_Subtract_Real64_obj
    !! `Real64` number - polynomial
    !!
  GENERIC, PUBLIC :: OPERATOR(-) => &
    & SubtractObjObj, SubtractObjMono, &
    & SubtractObjInt8, SubtractObjInt16, &
    & SubtractObjInt32, SubtractObjInt64, &
    & SubtractObjReal32, SubtractObjReal64, &
    & SubtractInt8Obj, SubtractInt16Obj, &
    & SubtractInt32Obj, SubtractInt64Obj, &
    & SubtractReal32Obj, SubtractReal64Obj
    !! `-` for polynomials, monomials and scalars
    !!
    !! OPERATOR(*)
    !!
  PROCEDURE, PUBLIC, PASS(obj1) :: MultiplicationObjObj => &
    & func_Multiplication_obj_obj
    !! polynomial * polynomial
  PROCEDURE, PUBLIC, PASS(obj2) :: MultiplicationMonoObj => &
    & func_Multiplication_mono_obj
    !! monomial * polynomial
  PROCEDURE, PUBLIC, PASS(obj1) :: MultiplicationObjMono => &
    & func_Multiplication_obj_mono
    !! polynomial * monomial
  PROCEDURE, PUBLIC, PASS(obj1) :: MultiplicationObjInt8 => &
    & func_Multiplication_obj_Int8
    !! polynomial * `Int8` integer
  PROCEDURE, PUBLIC, PASS(obj1) :: MultiplicationObjInt16 => &
    & func_Multiplication_obj_Int16
    !! polynomial * `Int16` integer
  PROCEDURE, PUBLIC, PASS(obj1) :: MultiplicationObjInt32 => &
    & func_Multiplication_obj_Int32
    !! polynomial * `Int32` integer
  PROCEDURE, PUBLIC, PASS(obj1) :: MultiplicationObjInt64 => &
    & func_Multiplication_obj_Int64
    !! polynomial * `Int64` integer
  PROCEDURE, PUBLIC, PASS(obj1) :: MultiplicationObjReal32 => &
    & func_Multiplication_obj_Real32
    !! polynomial * `Real32` number
  PROCEDURE, PUBLIC, PASS(obj1) :: MultiplicationObjReal64 => &
    & func_Multiplication_obj_Real64
    !! polynomial * `Real64` number
  PROCEDURE, PUBLIC, PASS(obj2) :: MultiplicationInt8Obj => &
    & func_Multiplication_Int8_obj
    !! `Int8` integer * polynomial
  PROCEDURE, PUBLIC, PASS(obj2) :: MultiplicationInt16Obj => &
    & func_Multiplication_Int16_obj
    !! `Int16` integer * polynomial
  PROCEDURE, PUBLIC, PASS(obj2) :: MultiplicationInt32Obj => &
    & func_Multiplication_Int32_obj
    !! `Int32` integer * polynomial
  PROCEDURE, PUBLIC, PASS(obj2) :: MultiplicationInt64Obj => &
    & func_Multiplication_Int64_obj
    !! `Int64` integer * polynomial
  PROCEDURE, PUBLIC, PASS(obj2) :: MultiplicationReal32Obj => &
    & func_Multiplication_Real32_obj
    !! `Real32` number * polynomial
  PROCEDURE, PUBLIC, PASS(obj2) :: MultiplicationReal64Obj => &
    & func_Multiplication_Real64_obj
    !! `Real64` number * polynomial
    !!
  GENERIC, PUBLIC :: OPERATOR(*) => &
    & MultiplicationObjObj, MultiplicationObjMono, &
    & MultiplicationObjInt8, MultiplicationObjInt16, &
    & MultiplicationObjInt32, MultiplicationObjInt64, &
    & MultiplicationObjReal32, MultiplicationObjReal64, &
    & MultiplicationInt8Obj, MultiplicationInt16Obj, &
    & MultiplicationInt32Obj, MultiplicationInt64Obj, &
    & MultiplicationReal32Obj, MultiplicationReal64Obj
    !! `*` for polynomials, monomials and scalars
    !!
    !! @AssignmentMethods
    !!
  PROCEDURE, PASS(obj) :: AssignObjObj => func_AssignObjObj
    !! Copy a polynomial
  PROCEDURE, PASS(obj) :: AssignObjMono => func_AssignObjMono
    !! Set from a monomial
  PROCEDURE, PUBLIC, PASS(obj) :: AssignObjInt8 => &
    & func_AssignObjInt8
    !! Set to a constant from an `Int8` integer
  PROCEDURE, PUBLIC, PASS(obj) :: AssignObjInt16 => &
    & func_AssignObjInt16
    !! Set to a constant from an `Int16` integer
  PROCEDURE, PUBLIC, PASS(obj) :: AssignObjInt32 => &
    & func_AssignObjInt32
    !! Set to a constant from an `Int32` integer
  PROCEDURE, PUBLIC, PASS(obj) :: AssignObjInt64 => &
    & func_AssignObjInt64
    !! Set to a constant from an `Int64` integer
  PROCEDURE, PUBLIC, PASS(obj) :: AssignObjReal32 => &
    & func_AssignObjReal32
    !! Set to a constant from a `Real32` number
  PROCEDURE, PUBLIC, PASS(obj) :: AssignObjReal64 => &
    & func_AssignObjReal64
    !! Set to a constant from a `Real64` number
  GENERIC, PUBLIC :: ASSIGNMENT(=) => AssignObjObj, &
    & AssignObjMono, AssignObjInt8, &
    & AssignObjInt16, AssignObjInt32, &
    & AssignObjInt64, AssignObjReal32, &
    & AssignObjReal64
    !! `obj = value` for polynomials, monomials and scalars
END TYPE Polynomial2D_

PUBLIC :: Polynomial2D_

!----------------------------------------------------------------------------
!                                                       Polynomial2DPointer_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Pointer wrapper for [[Polynomial2D_]]
!
! Use it to build arrays of pointers to polynomials. Each element
! holds one pointer in `ptr`. The pointer is null at the start.
!
! See also: [[Polynomial2D_Pointer]]

TYPE :: Polynomial2DPointer_
  CLASS(Polynomial2D_), POINTER :: ptr => NULL()
    !! pointer to a polynomial
END TYPE Polynomial2DPointer_

PUBLIC :: Polynomial2DPointer_

!----------------------------------------------------------------------------
!                                            Initiate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Initiate a 2D polynomial from coefficients and degrees
!
! Builds the polynomial `p(x, y)`. Term `i` of `p` is
! `coeff(i) * x**degree(i, 1) * y**degree(i, 2)`.
!
! Row `i` of `degree` holds the powers of the two variables in term `i`.
! The routine sorts the terms by the power of `x`.
! It sorts terms with the same power of `x` by the power of `y`.
! It adds the coefficients of terms that have equal powers.
!
! If `coeff` has size 0, the polynomial has no terms.
! The routine still sets the variable names.
!
! @note
! `coeff` and `degree` must have the same number of terms.
! A debug build stops the program if they differ.
! @endnote
!
! Changes:
!   - 2026-12-16: Sorted by both powers to merge all equal terms
!   - 2026-12-16: Accepted an empty `coeff`, checked sizes in debug builds
!
! Examples
!
! - [test 1](|classes|Polynomial2D/examples/Initiate_test_1.F90)
! - [test 2](|classes|Polynomial2D/examples/Initiate_test_2.F90)
!   without terms
!
! See also: [[Polynomial2D_:Deallocate]]

INTERFACE
  MODULE PURE SUBROUTINE func_Initiate(obj, coeff, degree, varname1, varname2)
    CLASS(Polynomial2D_), INTENT(INOUT) :: obj
    !! the polynomial to build
    REAL(DFP), INTENT(IN) :: coeff(:)
    !! coefficient of each term, `SIZE(coeff) = SIZE(degree, 1)`
    INTEGER(I4B), INTENT(IN) :: degree(:, :)
    !! powers of each term, shape `(SIZE(coeff), 2)`.
    !! Column 1 holds the powers of `x`, column 2 those of `y`.
    CHARACTER(*), INTENT(IN) :: varname1
    !! name of the first variable, for example `"x"`
    CHARACTER(*), INTENT(IN) :: varname2
    !! name of the second variable, for example `"y"`
  END SUBROUTINE func_Initiate
END INTERFACE

!----------------------------------------------------------------------------
!                                            Polynomial2D@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Construct a 2D polynomial with the function `Polynomial2D`
!
! Returns a new polynomial built from `coeff` and `degree`.
! It works like `Initiate`.
!
! @bug
! This routine may not work properly. See #137.
! @endbug
!
! Returns:
!   ans : `Polynomial2D_` - the new polynomial
!
! Examples
!
! - [test 1](|classes|Polynomial2D/examples/Polynomial2D_test_1.F90)
!
! See also: [[Polynomial2D_:Initiate]]

INTERFACE
  MODULE PURE FUNCTION func_Polynomial2D1(coeff, degree, varname1, varname2) &
    & RESULT(ans)
    REAL(DFP), INTENT(IN) :: coeff(:)
    !! coefficient of each term, `SIZE(coeff) = SIZE(degree, 1)`
    INTEGER(I4B), INTENT(IN) :: degree(:, :)
    !! powers of each term, shape `(SIZE(coeff), 2)`.
    !! Column 1 holds the powers of `x`, column 2 those of `y`.
    CHARACTER(*), INTENT(IN) :: varname1
    !! name of the first variable
    CHARACTER(*), INTENT(IN) :: varname2
    !! name of the second variable
    TYPE(Polynomial2D_) :: ans
    !! the new polynomial
  END FUNCTION func_Polynomial2D1
END INTERFACE

INTERFACE Polynomial2D
  MODULE PROCEDURE func_Polynomial2D1
END INTERFACE Polynomial2D

PUBLIC :: Polynomial2D

!----------------------------------------------------------------------------
!                                    Polynomial2D_Pointer@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Construct a 2D polynomial and return a pointer to it
!
! Allocates a new polynomial and builds it from `coeff` and `degree`.
! It works like `Initiate`.
!
! @note
! The caller owns the pointer and must deallocate it.
! @endnote
!
! Returns:
!   ans : pointer to the new `Polynomial2D_`
!
! Examples
!
! - [test 1](|classes|Polynomial2D/examples/Polynomial2D_Pointer_test_1.F90)
!
! See also: [[Polynomial2D_:Initiate]]

INTERFACE
  MODULE FUNCTION func_Polynomial2D_Pointer1(coeff, degree, varname1,&
    &  varname2) RESULT(ans)
    REAL(DFP), INTENT(IN) :: coeff(:)
    !! coefficient of each term, `SIZE(coeff) = SIZE(degree, 1)`
    INTEGER(I4B), INTENT(IN) :: degree(:, :)
    !! powers of each term, shape `(SIZE(coeff), 2)`.
    !! Column 1 holds the powers of `x`, column 2 those of `y`.
    CHARACTER(*), INTENT(IN) :: varname1
    !! name of the first variable
    CHARACTER(*), INTENT(IN) :: varname2
    !! name of the second variable
    CLASS(Polynomial2D_), POINTER :: ans
    !! pointer to the new polynomial
  END FUNCTION func_Polynomial2D_Pointer1
END INTERFACE

INTERFACE Polynomial2D_Pointer
  MODULE PROCEDURE func_Polynomial2D_Pointer1
END INTERFACE Polynomial2D_Pointer

PUBLIC :: Polynomial2D_Pointer

!----------------------------------------------------------------------------
!                                              Deallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Free the data of a 2D polynomial
!
! Frees the coefficients, the degrees and the monomials.
! It also frees the data of the parent type.
! It is safe to call on an empty object.
!
! Examples
!
! - [test 1](|classes|Polynomial2D/examples/Deallocate_test_1.F90)
!
! See also: [[Polynomial2D_:Initiate]]

INTERFACE
  MODULE SUBROUTINE func_Deallocate(obj)
    CLASS(Polynomial2D_), INTENT(INOUT) :: obj
    !! the polynomial to free
  END SUBROUTINE func_Deallocate
END INTERFACE

INTERFACE Polynomial2DDeallocate
  MODULE PROCEDURE func_Deallocate
END INTERFACE Polynomial2DDeallocate

PUBLIC :: Polynomial2DDeallocate

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Finalizer of `Polynomial2D_`
!
! The compiler calls this routine when it finalizes a `Polynomial2D_`
! object. The routine calls `Deallocate`.
!
! See also: [[Polynomial2D_:Deallocate]]

INTERFACE
  MODULE SUBROUTINE func_Final(obj)
    TYPE(Polynomial2D_), INTENT(INOUT) :: obj
    !! the polynomial to free
  END SUBROUTINE func_Final
END INTERFACE

!----------------------------------------------------------------------------
!                                                            Eval@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Value of the polynomial at the point `(x, y)`
!
! Computes the sum of `coeff(i) * x**degree(i, 1) * y**degree(i, 2)`
! over all terms.
! An empty polynomial gives 0.
!
! The function is elemental. `x` and `y` can be arrays of the same
! shape.
!
! Changes:
!   - 2026-12-16: Returned 0 for an empty polynomial
!
! Returns:
!   ans : REAL(DFP) - value of the polynomial
!
! Examples
!
! - [test 1](|classes|Polynomial2D/examples/EvalScalar_test_1.F90)
!
! See also: [[Polynomial2D_:EvalGradient]]

INTERFACE
  MODULE ELEMENTAL FUNCTION func_evalscalar(obj, x, y) RESULT(ans)
    CLASS(Polynomial2D_), INTENT(IN) :: obj
    !! the polynomial
    REAL(DFP), INTENT(IN) :: x
    !! first coordinate
    REAL(DFP), INTENT(IN) :: y
    !! second coordinate
    REAL(DFP) :: ans
    !! value of the polynomial at `(x, y)`
  END FUNCTION func_evalscalar
END INTERFACE

!----------------------------------------------------------------------------
!                                                            Eval@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Declared interface for evaluating at a vector of points
!
! This interface has no implementation in the submodule.
! No binding or generic name refers to it.
!
! @note
! Use `EvalScalar` instead. It is elemental and accepts arrays.
! @endnote
!
! See also: [[Polynomial2D_:EvalScalar]]

INTERFACE
  MODULE PURE FUNCTION func_evalvector(obj, x) RESULT(ans)
    CLASS(Polynomial2D_), INTENT(IN) :: obj
    !! the polynomial
    REAL(DFP), INTENT(IN) :: x(:)
    !! points
    REAL(DFP) :: ans(SIZE(x))
    !! values at the points
  END FUNCTION func_evalvector
END INTERFACE

!----------------------------------------------------------------------------
!                                                   EvalGradient@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Partial derivative of the polynomial at the point `(x, y)`
!
! Returns the derivative with respect to `x` if `dim` is 1.
! If `dim` is 2, it returns the derivative with respect to `y`.
! A debug build stops the program for any other `dim`.
! The function multiplies the derivative of each monomial by its
! coefficient and returns the sum.
! An empty polynomial gives 0.
!
! The function is elemental. `x`, `y` and `dim` can be arrays of the
! same shape.
!
! Changes:
!   - 2026-12-16: Multiplied each term by its coefficient
!
! Returns:
!   ans : REAL(DFP) - value of the partial derivative
!
! Examples
!
! - [test 1](|classes|Polynomial2D/examples/EvalGradient_test_1.F90)
!
! See also: [[Polynomial2D_:Grad]]

INTERFACE
  MODULE ELEMENTAL FUNCTION func_EvalGradient(obj, x, y, dim) RESULT(ans)
    CLASS(Polynomial2D_), INTENT(IN) :: obj
    !! the polynomial
    REAL(DFP), INTENT(IN) :: x
    !! first coordinate
    REAL(DFP), INTENT(IN) :: y
    !! second coordinate
    INTEGER(I4B), INTENT(IN) :: dim
    !! direction of the derivative, 1 for `x` and 2 for `y`
    REAL(DFP) :: ans
    !! value of the partial derivative at `(x, y)`
  END FUNCTION func_EvalGradient
END INTERFACE

!----------------------------------------------------------------------------
!                                                            Grad@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Partial derivative of the polynomial as a new polynomial
!
! Returns the derivative with respect to the variable number `dim`.
! The variable names stay the same.
! If `obj` is empty, the result is empty.
!
! You can also write `obj .Grad. dim`.
!
! @note
! `dim` must be 1 or 2. The routine does not check it.
! @endnote
!
! Returns:
!   ans : `Polynomial2D_` - the derivative
!
! Examples
!
! - [test 1](|classes|Polynomial2D/examples/Grad_test_1.F90)
!
! See also: [[Polynomial2D_:EvalGradient]]

INTERFACE
  MODULE FUNCTION func_Grad(obj, dim) RESULT(ans)
    CLASS(Polynomial2D_), INTENT(IN) :: obj
    !! the polynomial
    INTEGER(I4B), INTENT(IN) :: dim
    !! variable to differentiate, 1 for `x` and 2 for `y`
    TYPE(Polynomial2D_) :: ans
    !! the derivative
  END FUNCTION func_Grad
END INTERFACE

!----------------------------------------------------------------------------
!                                                 GetStringForUID@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Get a string that identifies the polynomial
!
! Joins the strings of all terms with `+`. The string of a term is its
! coefficient, `*` and the identifier string of its monomial. If the
! polynomial has no terms, the string is empty.
!
! The coefficient has 17 significant digits. Polynomials with different
! coefficients have different strings.
!
! Changes:
!   - 2026-12-16: Added the coefficients to the string
!
! Returns:
!   ans : String - identifier string
!
! Examples
!
! - [test 1](|classes|Polynomial2D/examples/GetStringForUID_test_1.F90)
! - [test 2](|classes|Polynomial2D/examples/GetStringForUID_test_2.F90)
!   different coefficients
!
! See also: [[Monomial2D_:GetStringForUID]]

INTERFACE
  MODULE ELEMENTAL FUNCTION func_GetStringForUID(obj) RESULT(ans)
    CLASS(Polynomial2D_), INTENT(IN) :: obj
    !! the polynomial
    TYPE(String) :: ans
    !! identifier string
  END FUNCTION func_GetStringForUID
END INTERFACE

!----------------------------------------------------------------------------
!                                                       GetDegree@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Get the powers of `x` and `y` of each term
!
! Returns a matrix with one row per term. Column 1 holds the power of
! `x`. Column 2 holds the power of `y`.
!
! If the polynomial has no terms, the matrix has size 0 by 2.
!
! Changes:
!   - 2026-12-16: Returned 0 by 2 instead of 0 by 0 without terms
!
! Returns:
!   ans : INTEGER(I4B) - powers, shape is (number of terms, 2)
!
! Examples
!
! - [test 1](|classes|Polynomial2D/examples/GetDegree_test_1.F90)
!
! See also: [[Polynomial2D_:GetCoeff]]

INTERFACE
  MODULE PURE FUNCTION func_GetDegree(obj) RESULT(ans)
    CLASS(Polynomial2D_), INTENT(IN) :: obj
    !! the polynomial
    INTEGER(I4B), ALLOCATABLE :: ans(:, :)
    !! powers of `x` (column 1) and `y` (column 2), one row per term
  END FUNCTION func_GetDegree
END INTERFACE

!----------------------------------------------------------------------------
!                                               GetDisplayString@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Get the polynomial as a printable string
!
! Returns the terms joined into one string. Each term is its
! coefficient followed by its monomial. A positive coefficient gets a
! leading `+`. A constant term shows its coefficient.
!
! The function skips terms whose coefficient is within `1.0E-10` of
! zero. If the polynomial has no terms, the string is empty.
!
! Returns:
!   ans : String - text form of the polynomial
!
! Examples
!
! - [test 1](|classes|Polynomial2D/examples/GetDisplayString_test_1.F90)
!
! See also: [[Polynomial2D_:Display]]

INTERFACE
  MODULE FUNCTION func_GetDisplayString(obj) RESULT(ans)
    CLASS(Polynomial2D_), INTENT(IN) :: obj
    !! the polynomial
    TYPE(String) :: ans
    !! text form of the polynomial
  END FUNCTION func_GetDisplayString
END INTERFACE

!----------------------------------------------------------------------------
!                                                       GetCoeff@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Get the coefficients of the polynomial
!
! Returns the coefficient of each term, in the order of the terms.
! If the polynomial has no terms, it returns an array of size 0.
!
! Returns:
!   ans : REAL(DFP) - coefficients, one per term
!
! Examples
!
! - [test 1](|classes|Polynomial2D/examples/GetCoeff_test_1.F90)
!
! See also: [[Polynomial2D_:GetDegree]]

INTERFACE
  MODULE PURE FUNCTION func_GetCoeff(obj) RESULT(ans)
    CLASS(Polynomial2D_), INTENT(IN) :: obj
    !! the polynomial
    REAL(DFP), ALLOCATABLE :: ans(:)
    !! coefficients, `SIZE(ans)` is the number of terms
  END FUNCTION func_GetCoeff
END INTERFACE

!----------------------------------------------------------------------------
!                                                        GetOrder@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-07-27
! summary: Get the order of the polynomial
!
! Returns the largest total degree over all terms. The total degree of
! a term is the power of `x` plus the power of `y`.
!
! If the polynomial has no terms, it returns 0.
!
! Returns:
!   ans : INTEGER(I4B) - order of the polynomial
!
! Formula:
!   $$ ans = \max_i (a_i + b_i) $$
!
! Examples
!
! - [test 1](|classes|Polynomial2D/examples/GetOrder_test_1.F90)

INTERFACE
  MODULE ELEMENTAL FUNCTION func_GetOrder(obj) RESULT(ans)
    CLASS(Polynomial2D_), INTENT(IN) :: obj
    !! the polynomial
    INTEGER(I4B) :: ans
    !! order of the polynomial
  END FUNCTION func_GetOrder
END INTERFACE

!----------------------------------------------------------------------------
!                                                          Display@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Display the polynomial as text
!
! Writes the text from `GetDisplayString` after the message `msg`.
!
! Examples
!
! - [test 1](|classes|Polynomial2D/examples/Display_test_1.F90)
!
! See also: [[Polynomial2D_:GetDisplayString]]

INTERFACE
  MODULE SUBROUTINE func_Display(obj, msg, unitno)
    CLASS(Polynomial2D_), INTENT(IN) :: obj
    !! the polynomial
    CHARACTER(*), INTENT(IN) :: msg
    !! message printed before the polynomial
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitno
    !! unit number of the output; if absent, the default of `Display`
  END SUBROUTINE func_Display
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

#include "./inc/AddOperator.inc"
#include "./inc/SubtractOperator.inc"
#include "./inc/MultiplicationOperator.inc"
#include "./inc/AssignOperator.inc"

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE Polynomial2D_Class
