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

MODULE Polynomial3D_Class
USE String_Class, ONLY: String
USE GlobalData
USE AbstractFunction_Class
USE Monomial3D_Class
IMPLICIT NONE
PRIVATE

!----------------------------------------------------------------------------
!                                                              Polynomial3D_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-07-26
! summary: Polynomial in three variables, stored as a sum of terms
!
! `Polynomial3D_` holds a polynomial in the variables `x`, `y` and `z`.
! Term `i` is `coeff(i) * x**a * y**b * z**c`.
! Here `a`, `b` and `c` are the entries of row `i` of `degree`.
! The component `x(i)` is the monomial of term `i`.
! All three components have the same number of terms.
!
! The type extends `AbstractFunction3D_`, which stores the variable
! names.
! Use `Initiate` or the function `Polynomial3D` to build an object.
! The components are private.
! Use `GetDegree` and `GetCoeff` to read them.
!
! The type supports the operators `+`, `-` and `*`, the assignment
! `=` and the operator `.Grad.`.
!
! Examples
!
! - [test 1](|classes|Polynomial3D/examples/Polynomial3D_test_1.F90)
!
! Changes:
!   - 2026-12-16: `Initiate` is a generic name
!
! See also: [[Polynomial3D_:Initiate]], [[Polynomial3D_:GetDegree]]

TYPE, EXTENDS(AbstractFunction3D_) :: Polynomial3D_
  PRIVATE
  INTEGER(I4B), ALLOCATABLE :: degree(:, :)
    !! powers of `x`, `y` and `z` in each term, shape is `(n, 3)`
  REAL(DFP), ALLOCATABLE :: coeff(:)
    !! coefficient of each term, size is `n`
  TYPE(Monomial3D_), ALLOCATABLE :: x(:)
    !! monomial of each term, size is `n`
CONTAINS
    !!
    !! @ConstructorMethods
    !!
  PROCEDURE, PUBLIC, PASS(obj) :: InitiateFromCoeff => func_Initiate
    !! Build the polynomial from coefficients and degrees
  GENERIC, PUBLIC :: Initiate => InitiateFromCoeff
    !! Build the polynomial, child types add their own routines
  PROCEDURE, PUBLIC, PASS(obj) :: Deallocate => func_Deallocate
  FINAL :: func_Final
    !!
    !! @GetMethods
    !!
  PROCEDURE, PUBLIC, PASS(obj) :: EvalScalar => func_EvalScalar
  PROCEDURE, PUBLIC, PASS(obj) :: EvalGradient => func_EvalGradient
  PROCEDURE, PUBLIC, PASS(obj) :: Grad => func_Grad
  PROCEDURE, PUBLIC, PASS(obj) :: GetStringForUID => func_GetStringForUID
  PROCEDURE, PUBLIC, PASS(obj) :: GetDegree => func_GetDegree
  PROCEDURE, PUBLIC, PASS(obj) :: GetDisplayString => &
    & func_GetDisplayString
  PROCEDURE, PUBLIC, PASS(obj) :: GetCoeff => &
    & func_GetCoeff
  PROCEDURE, PUBLIC, PASS(obj) :: GetOrder => &
    & func_GetOrder
    !!
  GENERIC, PUBLIC :: OPERATOR(.Grad.) => Grad
    !!
    !! @IOMethods
    !!
  PROCEDURE, PUBLIC, PASS(obj) :: Display => func_Display
    !!
    !! @OperatorMethods
    !!
    !! OPERATOR(+)
    !!
  PROCEDURE, PUBLIC, PASS(obj1) :: AddObjObj => func_Add_obj_obj
  PROCEDURE, PUBLIC, PASS(obj2) :: AddMonoObj => &
    & func_Add_mono_obj
  PROCEDURE, PUBLIC, PASS(obj1) :: AddObjMono => &
    & func_Add_obj_mono
  PROCEDURE, PUBLIC, PASS(obj1) :: AddObjInt8 => func_Add_obj_Int8
  PROCEDURE, PUBLIC, PASS(obj1) :: AddObjInt16 => func_Add_obj_Int16
  PROCEDURE, PUBLIC, PASS(obj1) :: AddObjInt32 => func_Add_obj_Int32
  PROCEDURE, PUBLIC, PASS(obj1) :: AddObjInt64 => func_Add_obj_Int64
  PROCEDURE, PUBLIC, PASS(obj1) :: AddObjReal32 => func_Add_obj_Real32
  PROCEDURE, PUBLIC, PASS(obj1) :: AddObjReal64 => func_Add_obj_Real64
  PROCEDURE, PUBLIC, PASS(obj2) :: AddInt8Obj => func_Add_Int8_obj
  PROCEDURE, PUBLIC, PASS(obj2) :: AddInt16Obj => func_Add_Int16_obj
  PROCEDURE, PUBLIC, PASS(obj2) :: AddInt32Obj => func_Add_Int32_obj
  PROCEDURE, PUBLIC, PASS(obj2) :: AddInt64Obj => func_Add_Int64_obj
  PROCEDURE, PUBLIC, PASS(obj2) :: AddReal32Obj => func_Add_Real32_obj
  PROCEDURE, PUBLIC, PASS(obj2) :: AddReal64Obj => func_Add_Real64_obj
    !!
  GENERIC, PUBLIC :: OPERATOR(+) => &
    & AddObjObj, AddObjMono, &
    & AddObjInt8, AddObjInt16, AddObjInt32, AddObjInt64, &
    & AddObjReal32, AddObjReal64, &
    & AddInt8Obj, AddInt16Obj, AddInt32Obj, AddInt64Obj, &
    & AddReal32Obj, AddReal64Obj
    !!
    !! OPERATOR(-)
    !!
  PROCEDURE, PUBLIC, PASS(obj1) :: SubtractObjObj => func_Subtract_obj_obj
  PROCEDURE, PUBLIC, PASS(obj2) :: SubtractMonoObj => &
    & func_Subtract_mono_obj
  PROCEDURE, PUBLIC, PASS(obj1) :: SubtractObjMono => &
    & func_Subtract_obj_mono
  PROCEDURE, PUBLIC, PASS(obj1) :: SubtractObjInt8 => &
    & func_Subtract_obj_Int8
  PROCEDURE, PUBLIC, PASS(obj1) :: SubtractObjInt16 => &
    & func_Subtract_obj_Int16
  PROCEDURE, PUBLIC, PASS(obj1) :: SubtractObjInt32 => &
    & func_Subtract_obj_Int32
  PROCEDURE, PUBLIC, PASS(obj1) :: SubtractObjInt64 => &
    & func_Subtract_obj_Int64
  PROCEDURE, PUBLIC, PASS(obj1) :: SubtractObjReal32 => &
    & func_Subtract_obj_Real32
  PROCEDURE, PUBLIC, PASS(obj1) :: SubtractObjReal64 => &
    & func_Subtract_obj_Real64
  PROCEDURE, PUBLIC, PASS(obj2) :: SubtractInt8Obj => &
    & func_Subtract_Int8_obj
  PROCEDURE, PUBLIC, PASS(obj2) :: SubtractInt16Obj => &
    & func_Subtract_Int16_obj
  PROCEDURE, PUBLIC, PASS(obj2) :: SubtractInt32Obj => &
    & func_Subtract_Int32_obj
  PROCEDURE, PUBLIC, PASS(obj2) :: SubtractInt64Obj => &
    & func_Subtract_Int64_obj
  PROCEDURE, PUBLIC, PASS(obj2) :: SubtractReal32Obj => &
    & func_Subtract_Real32_obj
  PROCEDURE, PUBLIC, PASS(obj2) :: SubtractReal64Obj => &
    & func_Subtract_Real64_obj
    !!
  GENERIC, PUBLIC :: OPERATOR(-) => &
    & SubtractObjObj, SubtractObjMono, &
    & SubtractObjInt8, SubtractObjInt16, &
    & SubtractObjInt32, SubtractObjInt64, &
    & SubtractObjReal32, SubtractObjReal64, &
    & SubtractInt8Obj, SubtractInt16Obj, &
    & SubtractInt32Obj, SubtractInt64Obj, &
    & SubtractReal32Obj, SubtractReal64Obj
    !!
    !! OPERATOR(*)
    !!
  PROCEDURE, PUBLIC, PASS(obj1) :: MultiplicationObjObj => &
    & func_Multiplication_obj_obj
  PROCEDURE, PUBLIC, PASS(obj2) :: MultiplicationMonoObj => &
    & func_Multiplication_mono_obj
  PROCEDURE, PUBLIC, PASS(obj1) :: MultiplicationObjMono => &
    & func_Multiplication_obj_mono
  PROCEDURE, PUBLIC, PASS(obj1) :: MultiplicationObjInt8 => &
    & func_Multiplication_obj_Int8
  PROCEDURE, PUBLIC, PASS(obj1) :: MultiplicationObjInt16 => &
    & func_Multiplication_obj_Int16
  PROCEDURE, PUBLIC, PASS(obj1) :: MultiplicationObjInt32 => &
    & func_Multiplication_obj_Int32
  PROCEDURE, PUBLIC, PASS(obj1) :: MultiplicationObjInt64 => &
    & func_Multiplication_obj_Int64
  PROCEDURE, PUBLIC, PASS(obj1) :: MultiplicationObjReal32 => &
    & func_Multiplication_obj_Real32
  PROCEDURE, PUBLIC, PASS(obj1) :: MultiplicationObjReal64 => &
    & func_Multiplication_obj_Real64
  PROCEDURE, PUBLIC, PASS(obj2) :: MultiplicationInt8Obj => &
    & func_Multiplication_Int8_obj
  PROCEDURE, PUBLIC, PASS(obj2) :: MultiplicationInt16Obj => &
    & func_Multiplication_Int16_obj
  PROCEDURE, PUBLIC, PASS(obj2) :: MultiplicationInt32Obj => &
    & func_Multiplication_Int32_obj
  PROCEDURE, PUBLIC, PASS(obj2) :: MultiplicationInt64Obj => &
    & func_Multiplication_Int64_obj
  PROCEDURE, PUBLIC, PASS(obj2) :: MultiplicationReal32Obj => &
    & func_Multiplication_Real32_obj
  PROCEDURE, PUBLIC, PASS(obj2) :: MultiplicationReal64Obj => &
    & func_Multiplication_Real64_obj
    !!
  GENERIC, PUBLIC :: OPERATOR(*) => &
    & MultiplicationObjObj, MultiplicationObjMono, &
    & MultiplicationObjInt8, MultiplicationObjInt16, &
    & MultiplicationObjInt32, MultiplicationObjInt64, &
    & MultiplicationObjReal32, MultiplicationObjReal64, &
    & MultiplicationInt8Obj, MultiplicationInt16Obj, &
    & MultiplicationInt32Obj, MultiplicationInt64Obj, &
    & MultiplicationReal32Obj, MultiplicationReal64Obj
    !!
    !! @AssignmentMethods
    !!
  PROCEDURE, PASS(obj) :: AssignObjObj => func_AssignObjObj
  PROCEDURE, PASS(obj) :: AssignObjMono => func_AssignObjMono
  PROCEDURE, PUBLIC, PASS(obj) :: AssignObjInt8 => &
    & func_AssignObjInt8
  PROCEDURE, PUBLIC, PASS(obj) :: AssignObjInt16 => &
    & func_AssignObjInt16
  PROCEDURE, PUBLIC, PASS(obj) :: AssignObjInt32 => &
    & func_AssignObjInt32
  PROCEDURE, PUBLIC, PASS(obj) :: AssignObjInt64 => &
    & func_AssignObjInt64
  PROCEDURE, PUBLIC, PASS(obj) :: AssignObjReal32 => &
    & func_AssignObjReal32
  PROCEDURE, PUBLIC, PASS(obj) :: AssignObjReal64 => &
    & func_AssignObjReal64
  GENERIC, PUBLIC :: ASSIGNMENT(=) => AssignObjObj, &
    & AssignObjMono, AssignObjInt8, &
    & AssignObjInt16, AssignObjInt32, &
    & AssignObjInt64, AssignObjReal32, &
    & AssignObjReal64
END TYPE Polynomial3D_

PUBLIC :: Polynomial3D_

!----------------------------------------------------------------------------
!                                                       Polynomial3DPointer_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Wrapper that holds a pointer to a polynomial
!
! `Polynomial3DPointer_` holds one pointer to a `Polynomial3D_`.
! Use it to build arrays of polynomial pointers.
! The pointer is null at the start.
! The wrapper does not own the target and never frees it.

TYPE :: Polynomial3DPointer_
  CLASS(Polynomial3D_), POINTER :: ptr => NULL()
    !! pointer to the polynomial
END TYPE Polynomial3DPointer_

PUBLIC :: Polynomial3DPointer_

!----------------------------------------------------------------------------
!                                            Initiate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-18
! summary: Initiate a polynomial in three variables from its terms
!
! Builds the polynomial `obj` as a sum of terms.
! Term `i` is `coeff(i) * x**a * y**b * z**c`.
! Here `a`, `b` and `c` are `degree(i, 1)`, `degree(i, 2)` and
! `degree(i, 3)`.
! The arguments `varname1`, `varname2` and `varname3` give the names
! of the variables `x`, `y` and `z`.
!
! The routine sorts the terms by the power of `x`, then `y`, then `z`.
! It adds the coefficients of terms that have the same three degrees.
! The result holds one term for each triple of degrees.
! The input order of the terms does not matter.
!
! @note
! The arrays `coeff` and `degree` must hold at least one term.
! @endnote
!
! Examples
!
! - [test 1](|classes|Polynomial3D/examples/Initiate_test_1.F90)
!
! See also: [[Polynomial3D_:Polynomial3D]]

INTERFACE
  MODULE PURE SUBROUTINE func_Initiate(obj, coeff, degree, varname1, &
    & varname2, varname3)
    CLASS(Polynomial3D_), INTENT(INOUT) :: obj
    !! the polynomial to initiate
    REAL(DFP), INTENT(IN) :: coeff(:)
    !! coefficient of each term, size is the number of terms
    INTEGER(I4B), INTENT(IN) :: degree(:, :)
    !! powers of `x`, `y` and `z` in each term, shape is
    !! `(SIZE(coeff), 3)`
    CHARACTER(LEN=*), INTENT(IN) :: varname1
    !! name of the variable `x`
    CHARACTER(LEN=*), INTENT(IN) :: varname2
    !! name of the variable `y`
    CHARACTER(LEN=*), INTENT(IN) :: varname3
    !! name of the variable `z`
  END SUBROUTINE func_Initiate
END INTERFACE

!----------------------------------------------------------------------------
!                                            Polynomial3D@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-18
! summary: Returns a polynomial in three variables from its terms
!
! Builds a `Polynomial3D_` from the coefficients and degrees of its
! terms.
! It calls `Initiate` on the result, so it follows the same rules.
! It merges like terms as `Initiate` does.
!
! @bug
! This function does not work properly. See #137.
! @endbug
!
! Returns:
!   ans : `Polynomial3D_` - the polynomial
!
! Examples
!
! - [test 1](|classes|Polynomial3D/examples/Polynomial3D_test_1.F90)
!
! See also: [[Polynomial3D_:Initiate]]

INTERFACE
  MODULE PURE FUNCTION func_Polynomial3D1(coeff, degree, varname1,&
    & varname2, varname3) RESULT(ans)
    REAL(DFP), INTENT(IN) :: coeff(:)
    !! coefficient of each term, size is the number of terms
    INTEGER(I4B), INTENT(IN) :: degree(:, :)
    !! powers of `x`, `y` and `z` in each term, shape is
    !! `(SIZE(coeff), 3)`
    CHARACTER(LEN=*), INTENT(IN) :: varname1
    !! name of the variable `x`
    CHARACTER(LEN=*), INTENT(IN) :: varname2
    !! name of the variable `y`
    CHARACTER(LEN=*), INTENT(IN) :: varname3
    !! name of the variable `z`
    TYPE(Polynomial3D_) :: ans
    !! the polynomial
  END FUNCTION func_Polynomial3D1
END INTERFACE

INTERFACE Polynomial3D
  MODULE PROCEDURE func_Polynomial3D1
END INTERFACE Polynomial3D

PUBLIC :: Polynomial3D

!----------------------------------------------------------------------------
!                                    Polynomial3D_Pointer@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-18
! summary: Returns a pointer to a new polynomial in three variables
!
! Allocates a new `Polynomial3D_` and initiates it from the
! coefficients and degrees of its terms.
! The rules of `Initiate` apply.
!
! @note
! The caller owns the pointer. Deallocate it when it is no longer
! needed.
! @endnote
!
! Returns:
!   ans : `CLASS(Polynomial3D_), POINTER` - the new polynomial
!
! Examples
!
! - [test 1](|classes|Polynomial3D/examples/Polynomial3D_Pointer_test_1.F90)
!
! See also: [[Polynomial3D_:Initiate]]

INTERFACE
  MODULE FUNCTION func_Polynomial3D_Pointer1(coeff, degree, varname1, &
    & varname2, varname3) RESULT(ans)
    REAL(DFP), INTENT(IN) :: coeff(:)
    !! coefficient of each term, size is the number of terms
    INTEGER(I4B), INTENT(IN) :: degree(:, :)
    !! powers of `x`, `y` and `z` in each term, shape is
    !! `(SIZE(coeff), 3)`
    CHARACTER(LEN=*), INTENT(IN) :: varname1
    !! name of the variable `x`
    CHARACTER(LEN=*), INTENT(IN) :: varname2
    !! name of the variable `y`
    CHARACTER(LEN=*), INTENT(IN) :: varname3
    !! name of the variable `z`
    CLASS(Polynomial3D_), POINTER :: ans
    !! pointer to the new polynomial
  END FUNCTION func_Polynomial3D_Pointer1
END INTERFACE

INTERFACE Polynomial3D_Pointer
  MODULE PROCEDURE func_Polynomial3D_Pointer1
END INTERFACE Polynomial3D_Pointer

PUBLIC :: Polynomial3D_Pointer

!----------------------------------------------------------------------------
!                                              Deallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-18
! summary: Deallocates the data of a polynomial
!
! Frees the degrees, the coefficients and the terms of `obj`.
! It also clears the data of the parent class.
!
! Examples
!
! - [test 1](|classes|Polynomial3D/examples/Deallocate_test_1.F90)
!
! See also: [[Polynomial3D_:Initiate]]

INTERFACE
  MODULE SUBROUTINE func_Deallocate(obj)
    CLASS(Polynomial3D_), INTENT(INOUT) :: obj
    !! the polynomial to clear
  END SUBROUTINE func_Deallocate
END INTERFACE

INTERFACE Polynomial3DDeallocate
  MODULE PROCEDURE func_Deallocate
END INTERFACE Polynomial3DDeallocate

PUBLIC :: Polynomial3DDeallocate

!----------------------------------------------------------------------------
!                                                    Final@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Finalizer of the polynomial
!
! The compiler calls this routine when a `Polynomial3D_` object goes
! away.
! It calls `Deallocate` on `obj`.
!
! See also: [[Polynomial3D_:Deallocate]]

INTERFACE
  MODULE SUBROUTINE func_Final(obj)
    TYPE(Polynomial3D_), INTENT(INOUT) :: obj
    !! the polynomial to finalize
  END SUBROUTINE func_Final
END INTERFACE

!----------------------------------------------------------------------------
!                                                            Eval@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-18
! summary: Evaluates the polynomial at a point
!
! Returns the value of the polynomial at the point `(x, y, z)`.
! It sums the value of every term.
! The value of a term is its coefficient times its monomial.
! If `obj` is not initiated, the result is zero.
!
! The function is elemental, so the arguments can be arrays of the
! same shape.
!
! Returns:
!   ans : REAL(DFP) - value of the polynomial at `(x, y, z)`
!
! Examples
!
! - [test 1](|classes|Polynomial3D/examples/EvalScalar_test_1.F90)
!
! See also: [[Polynomial3D_:EvalGradient]]

INTERFACE
  MODULE ELEMENTAL FUNCTION func_evalscalar(obj, x, y, z) RESULT(ans)
    CLASS(Polynomial3D_), INTENT(IN) :: obj
    !! the polynomial
    REAL(DFP), INTENT(IN) :: x
    !! x coordinate of the point
    REAL(DFP), INTENT(IN) :: y
    !! y coordinate of the point
    REAL(DFP), INTENT(IN) :: z
    !! z coordinate of the point
    REAL(DFP) :: ans
    !! value of the polynomial
  END FUNCTION func_evalscalar
END INTERFACE

!----------------------------------------------------------------------------
!                                                   EvalGradient@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-18
! summary: Evaluates one partial derivative of the polynomial at a point
!
! Returns the partial derivative of the polynomial with respect to
! one variable, evaluated at the point `(x, y, z)`.
! The argument `dim` selects the variable: 1 for `x`, 2 for `y` and
! 3 for `z`.
! It sums the derivative of every term, including its coefficient.
! If `obj` is not initiated, the result is zero.
!
! The function is elemental, so the arguments can be arrays of the
! same shape.
!
! Returns:
!   ans : REAL(DFP) - value of the partial derivative at `(x, y, z)`
!
! Examples
!
! - [test 1](|classes|Polynomial3D/examples/EvalGradient_test_1.F90)
!
! See also: [[Polynomial3D_:EvalScalar]], [[Polynomial3D_:Grad]]

INTERFACE
  MODULE ELEMENTAL FUNCTION func_EvalGradient(obj, x, y, z, dim) &
    & RESULT(ans)
    CLASS(Polynomial3D_), INTENT(IN) :: obj
    !! the polynomial
    REAL(DFP), INTENT(IN) :: x
    !! x coordinate of the point
    REAL(DFP), INTENT(IN) :: y
    !! y coordinate of the point
    REAL(DFP), INTENT(IN) :: z
    !! z coordinate of the point
    INTEGER(I4B), INTENT(IN) :: dim
    !! variable to differentiate with, 1 (x), 2 (y) or 3 (z)
    REAL(DFP) :: ans
    !! value of the partial derivative
  END FUNCTION func_EvalGradient
END INTERFACE

!----------------------------------------------------------------------------
!                                                            Grad@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-18
! summary: Returns one partial derivative as a new polynomial
!
! Differentiates the polynomial with respect to one variable.
! The argument `dim` selects the variable: 1 for `x`, 2 for `y` and
! 3 for `z`.
! The result uses the same variable names as `obj`.
!
! A term that does not contain the variable stays in the result with
! a zero coefficient.
! If `obj` is not initiated, `ans` is not initiated either.
!
! The binding is also available as the operator `.Grad.`.
!
! Returns:
!   ans : `Polynomial3D_` - the partial derivative of `obj`
!
! Examples
!
! - [test 1](|classes|Polynomial3D/examples/Grad_test_1.F90)
!
! See also: [[Polynomial3D_:EvalGradient]]

INTERFACE
  MODULE FUNCTION func_Grad(obj, dim) RESULT(ans)
    CLASS(Polynomial3D_), INTENT(IN) :: obj
    !! the polynomial
    INTEGER(I4B), INTENT(IN) :: dim
    !! variable to differentiate with, 1 (x), 2 (y) or 3 (z)
    TYPE(Polynomial3D_) :: ans
    !! the partial derivative
  END FUNCTION func_Grad
END INTERFACE

!----------------------------------------------------------------------------
!                                                 GetStringForUID@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-18
! summary: Returns a string that identifies the polynomial
!
! Joins the identifier strings of all terms into one string.
! The string is empty if `obj` is not initiated.
!
! Returns:
!   ans : TYPE(String) - identifier string of the polynomial
!
! Examples
!
! - [test 1](|classes|Polynomial3D/examples/GetStringForUID_test_1.F90)
!
! See also: [[Polynomial3D_:GetDisplayString]]

INTERFACE
  MODULE ELEMENTAL FUNCTION func_GetStringForUID(obj) RESULT(ans)
    CLASS(Polynomial3D_), INTENT(IN) :: obj
    !! the polynomial
    TYPE(String) :: ans
    !! identifier string
  END FUNCTION func_GetStringForUID
END INTERFACE

!----------------------------------------------------------------------------
!                                               GetDisplayString@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-18
! summary: Returns the polynomial as a printable string
!
! Writes each term as its coefficient followed by its variables.
! A positive coefficient gets a leading `+`.
! The routine skips terms whose coefficient is zero within `1.0E-10`.
! The string is empty if `obj` is not initiated.
!
! Returns:
!   ans : TYPE(String) - the polynomial as text
!
! Examples
!
! - [test 1](|classes|Polynomial3D/examples/GetDisplayString_test_1.F90)
!
! See also: [[Polynomial3D_:Display]]

INTERFACE
  MODULE FUNCTION func_GetDisplayString(obj) RESULT(ans)
    CLASS(Polynomial3D_), INTENT(IN) :: obj
    !! the polynomial
    TYPE(String) :: ans
    !! the polynomial as text
  END FUNCTION func_GetDisplayString
END INTERFACE

!----------------------------------------------------------------------------
!                                                       GetDegree@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-18
! summary: Returns the powers of the variables in each term
!
! Returns a copy of the degree array of the polynomial.
! Row `i` holds the powers of `x`, `y` and `z` in term `i`.
! If `obj` is not initiated, the result has shape `(0, 0)`.
!
! Returns:
!   ans : INTEGER(I4B), ALLOCATABLE - powers, shape is `(n, 3)`
!
! Examples
!
! - [test 1](|classes|Polynomial3D/examples/GetDegree_test_1.F90)
!
! See also: [[Polynomial3D_:GetCoeff]]

INTERFACE
  MODULE PURE FUNCTION func_GetDegree(obj) RESULT(ans)
    CLASS(Polynomial3D_), INTENT(IN) :: obj
    !! the polynomial
    INTEGER(I4B), ALLOCATABLE :: ans(:, :)
    !! powers of `x`, `y` and `z` in each term
  END FUNCTION func_GetDegree
END INTERFACE

!----------------------------------------------------------------------------
!                                                       GetCoeff@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-18
! summary: Returns the coefficients of the terms
!
! Returns a copy of the coefficient of each term.
! The order matches the rows of the array that `GetDegree` returns.
! If `obj` is not initiated, the result has size zero.
!
! Returns:
!   ans : REAL(DFP), ALLOCATABLE - coefficients, size is the number of terms
!
! Examples
!
! - [test 1](|classes|Polynomial3D/examples/GetCoeff_test_1.F90)
!
! See also: [[Polynomial3D_:GetDegree]]

INTERFACE
  MODULE PURE FUNCTION func_GetCoeff(obj) RESULT(ans)
    CLASS(Polynomial3D_), INTENT(IN) :: obj
    !! the polynomial
    REAL(DFP), ALLOCATABLE :: ans(:)
    !! coefficient of each term
  END FUNCTION func_GetCoeff
END INTERFACE

!----------------------------------------------------------------------------
!                                                        GetOrder@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-07-27
! summary: Returns the order of the polynomial
!
! Returns the highest total degree among the terms.
! The total degree of a term is the sum of its powers of `x`, `y`
! and `z`.
! If `obj` is not initiated, the result is zero.
!
! Returns:
!   ans : INTEGER(I4B) - order of the polynomial
!
! Formula:
!   $$ ans = \max_i (a_i + b_i + c_i) $$
!
! Here `a_i`, `b_i` and `c_i` are the powers of `x`, `y` and `z` in
! term `i`.
!
! Examples
!
! - [test 1](|classes|Polynomial3D/examples/GetOrder_test_1.F90)
!
! See also: [[Polynomial3D_:GetDegree]]

INTERFACE
  MODULE ELEMENTAL FUNCTION func_GetOrder(obj) RESULT(ans)
    CLASS(Polynomial3D_), INTENT(IN) :: obj
    !! the polynomial
    INTEGER(I4B) :: ans
    !! order of the polynomial
  END FUNCTION func_GetOrder
END INTERFACE

!----------------------------------------------------------------------------
!                                                          Display@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-18
! summary: Prints a polynomial with a message
!
! Prints the message `msg`, then the text of the polynomial.
! The text is the one that `GetDisplayString` returns.
! If `unitno` is absent, the output goes to the standard output.
!
! Examples
!
! - [test 1](|classes|Polynomial3D/examples/Display_test_1.F90)
!
! See also: [[Polynomial3D_:GetDisplayString]]

INTERFACE
  MODULE SUBROUTINE func_Display(obj, msg, unitno)
    CLASS(Polynomial3D_), INTENT(IN) :: obj
    !! the polynomial to print
    CHARACTER(LEN=*), INTENT(IN) :: msg
    !! message printed before the polynomial
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitno
    !! unit number of the output, default is the standard output
  END SUBROUTINE func_Display
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

#include "./include/AddOperator.F90"
#include "./include/SubtractOperator.F90"
#include "./include/MultiplicationOperator.F90"
#include "./include/AssignOperator.F90"

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE Polynomial3D_Class
