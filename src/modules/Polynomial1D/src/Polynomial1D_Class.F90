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

MODULE Polynomial1D_Class
USE AbstractFunction_Class, ONLY: AbstractFunction1D_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: INT16
USE GlobalData, ONLY: INT32
USE GlobalData, ONLY: INT64
USE GlobalData, ONLY: INT8
USE GlobalData, ONLY: REAL32
USE GlobalData, ONLY: REAL64
USE Monomial1D_Class, ONLY: Monomial1D
USE Monomial1D_Class, ONLY: Monomial1D_
USE String_Class, ONLY: String
IMPLICIT NONE
PRIVATE

!----------------------------------------------------------------------------
!                                                              Polynomial1D_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-07-26
! summary: Polynomial in one variable, a sum of monomials with coefficients
!
! A `Polynomial1D_` stores the polynomial
! $$ p(x) = \sum_{i=1}^{n} c_i x^{d_i} $$
! as a list of degrees `d_i` and coefficients `c_i`.
! The degrees are distinct and sorted in increasing order.
!
! It extends [[AbstractFunction1D_]]. The variable name is the component
! `varname` of the parent type.
!
! Use [[Polynomial1D]] or [[Polynomial1D_Pointer]] to create one.
!
! Examples
!
! - [test 1](|classes|Polynomial1D/examples/Polynomial1D_test_1.F90)
!
! See also: [[Monomial1D_]], [[Polynomial1DPointer_]]

TYPE, EXTENDS(AbstractFunction1D_) :: Polynomial1D_
  PRIVATE
  INTEGER(I4B), ALLOCATABLE :: degree(:)
  !! degree of each monomial, sorted in increasing order, no repeats
  REAL(DFP), ALLOCATABLE :: coeff(:)
  !! coefficient of each monomial, same size as `degree`
  TYPE(Monomial1D_), ALLOCATABLE :: x(:)
  !! monomial of each term, same size as `degree`
CONTAINS
  !!
  !! @ConstructorMethods
  !!
  PROCEDURE, PUBLIC, PASS(obj) :: DEALLOCATE => func_Deallocate
  FINAL :: func_Final
  !!
  !! @GetMethods
  !!
  PROCEDURE, PUBLIC, PASS(obj) :: EvalScalar => func_EvalScalar
  PROCEDURE, PUBLIC, PASS(obj) :: EvalVector => func_EvalVector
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
  PROCEDURE, PUBLIC, PASS(obj2) :: AddMonoObj => &
    & func_Add_mono_obj
  PROCEDURE, PUBLIC, PASS(obj1) :: AddObjMono => &
    & func_Add_obj_mono
  PROCEDURE, PRIVATE, PASS(obj1) :: AddObjObj => func_Add_obj_obj
  PROCEDURE, PRIVATE, PASS(obj1) :: AddObjInt8 => func_Add_obj_Int8
  PROCEDURE, PRIVATE, PASS(obj1) :: AddObjInt16 => func_Add_obj_Int16
  PROCEDURE, PRIVATE, PASS(obj1) :: AddObjInt32 => func_Add_obj_Int32
  PROCEDURE, PRIVATE, PASS(obj1) :: AddObjInt64 => func_Add_obj_Int64
  PROCEDURE, PRIVATE, PASS(obj1) :: AddObjReal32 => func_Add_obj_Real32
  PROCEDURE, PRIVATE, PASS(obj1) :: AddObjReal64 => func_Add_obj_Real64
  PROCEDURE, PRIVATE, PASS(obj2) :: AddInt8Obj => func_Add_Int8_obj
  PROCEDURE, PRIVATE, PASS(obj2) :: AddInt16Obj => func_Add_Int16_obj
  PROCEDURE, PRIVATE, PASS(obj2) :: AddInt32Obj => func_Add_Int32_obj
  PROCEDURE, PRIVATE, PASS(obj2) :: AddInt64Obj => func_Add_Int64_obj
  PROCEDURE, PRIVATE, PASS(obj2) :: AddReal32Obj => func_Add_Real32_obj
  PROCEDURE, PRIVATE, PASS(obj2) :: AddReal64Obj => func_Add_Real64_obj
  GENERIC, PUBLIC :: OPERATOR(+) => AddObjObj, AddObjInt8, AddObjInt16, &
    & AddObjInt32, AddObjInt64, AddObjReal32, AddObjReal64, &
    & AddInt8Obj, AddInt16Obj, AddInt32Obj, AddInt64Obj, &
    & AddReal32Obj, AddReal64Obj, AddObjMono, AddMonoObj
  !!
  !! OPERATOR(-)
  !!
  PROCEDURE, PUBLIC, PASS(obj2) :: SubtractMonoObj => &
    & func_Subtract_mono_obj
  PROCEDURE, PUBLIC, PASS(obj1) :: SubtractObjMono => &
    & func_Subtract_obj_mono
  PROCEDURE, PUBLIC, PASS(obj1) :: SubtractObjObj => func_Subtract_obj_obj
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
  GENERIC, PUBLIC :: OPERATOR(-) => SubtractObjObj, &
    & SubtractObjInt8, SubtractObjInt16, &
    & SubtractObjInt32, SubtractObjInt64, SubtractObjReal32, &
    & SubtractObjReal64, &
    & SubtractInt8Obj, SubtractInt16Obj, SubtractInt32Obj, &
    & SubtractInt64Obj, &
    & SubtractReal32Obj, SubtractReal64Obj, &
    & SubtractMonoObj, SubtractObjMono
  !!
  !! OPERATOR(*)
  !!
  PROCEDURE, PUBLIC, PASS(obj2) :: MultiplicationMonoObj => &
    & func_Multiplication_mono_obj
  PROCEDURE, PUBLIC, PASS(obj1) :: MultiplicationObjMono => &
    & func_Multiplication_obj_mono
  PROCEDURE, PUBLIC, PASS(obj1) :: MultiplicationObjObj => &
    & func_Multiplication_obj_obj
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
  GENERIC, PUBLIC :: OPERATOR(*) => MultiplicationObjObj, &
    & MultiplicationObjInt8, MultiplicationObjInt16, &
    & MultiplicationObjInt32, MultiplicationObjInt64, &
    & MultiplicationObjReal32, &
    & MultiplicationObjReal64, &
    & MultiplicationInt8Obj, MultiplicationInt16Obj, &
    & MultiplicationInt32Obj, &
    & MultiplicationInt64Obj, &
    & MultiplicationReal32Obj, MultiplicationReal64Obj, &
    & MultiplicationMonoObj, MultiplicationObjMono
  !!
  !! @AssignmentMethods
  !!
  PROCEDURE, PUBLIC, PASS(obj) :: AssignObjMono => func_AssignObjMono
  PROCEDURE, PUBLIC, PASS(obj) :: AssignObjObj => func_AssignObjObj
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
  GENERIC, PUBLIC :: ASSIGNMENT(=) => &
    & AssignObjObj, AssignObjInt8, &
    & AssignObjInt16, AssignObjInt32, &
    & AssignObjInt64, AssignObjReal32, &
    & AssignObjReal64, AssignObjMono
END TYPE Polynomial1D_

PUBLIC :: Polynomial1D_

!----------------------------------------------------------------------------
!                                                         Polynomial1DPointer_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Pointer wrapper for [[Polynomial1D_]]
!
! This type holds one pointer to a [[Polynomial1D_]].
! It lets you build arrays of pointers to polynomials.
!
! Examples
!
! - [test 1](|classes|Polynomial1D/examples/Polynomial1D_Pointer_test_1.F90)
!
! See also: [[Polynomial1D_Pointer]]

TYPE :: Polynomial1DPointer_
  CLASS(Polynomial1D_), POINTER :: ptr => NULL()
  !! pointer to the polynomial, disassociated by default
END TYPE Polynomial1DPointer_

PUBLIC :: Polynomial1DPointer_

!----------------------------------------------------------------------------
!                                             Polynomial1D@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Creates a polynomial from coefficients and degrees
!
! Returns the polynomial with the term `coeff(i) * varname**degree(i)`
! for each `i`.
!
! The function sorts the terms by increasing degree.
! If a degree appears more than once, it adds the matching coefficients.
! It keeps terms with a zero coefficient.
! If `degree` has size 0, the result is the zero polynomial.
!
! @note
! `coeff` and `degree` must have the same size.
! In debug builds, the program stops if the sizes differ.
! @endnote
!
! Changes:
!   - 2026-12-16: Debug builds check the sizes of `coeff` and `degree`
!   - 2026-12-16: Arrays of size 0 give the zero polynomial
!   - 2026-12-16: The result stores the variable name
!
! Returns:
!   ans : [[Polynomial1D_]] - the polynomial
!
! Examples
!
! - [test 1](|classes|Polynomial1D/examples/Polynomial1D_test_1.F90)
!
! See also: [[Polynomial1D_Pointer]]

INTERFACE
  MODULE PURE FUNCTION func_Polynomial1D1(coeff, degree, varname) &
    & RESULT(ans)
    REAL(DFP), INTENT(IN) :: coeff(:)
      !! coefficient of each term
    INTEGER(I4B), INTENT(IN) :: degree(:)
      !! degree of each term, `SIZE(degree) = SIZE(coeff)`
    CHARACTER(*), INTENT(IN) :: varname
      !! name of the variable
    TYPE(Polynomial1D_) :: ans
      !! the polynomial
  END FUNCTION func_Polynomial1D1
END INTERFACE

INTERFACE Polynomial1D
  MODULE PROCEDURE func_Polynomial1D1
END INTERFACE Polynomial1D

PUBLIC :: Polynomial1D

!----------------------------------------------------------------------------
!                                     Polynomial1D_Pointer@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Creates a pointer to a new polynomial
!
! Allocates a new polynomial and returns a pointer to it.
! The terms are `coeff(i) * varname**degree(i)`.
!
! The function sorts the terms by increasing degree.
! If a degree appears more than once, it adds the matching coefficients.
! It keeps terms with a zero coefficient.
! If `degree` has size 0, the result is the zero polynomial.
!
! @note
! The caller owns the pointer and must deallocate it.
! `coeff` and `degree` must have the same size.
! Debug builds raise an error if the sizes differ.
! @endnote
!
! Changes:
!   - 2026-12-16: Debug builds check the sizes of `coeff` and `degree`
!   - 2026-12-16: Arrays of size 0 give the zero polynomial
!   - 2026-12-16: The result stores the variable name
!
! Returns:
!   ans : pointer to the new [[Polynomial1D_]]
!
! Examples
!
! - [test 1](|classes|Polynomial1D/examples/Polynomial1D_Pointer_test_1.F90)
! - [test 2](|classes|Polynomial1D/examples/Polynomial1D_Pointer_test_2.F90)
!
! See also: [[Polynomial1D]]

INTERFACE
  MODULE FUNCTION func_Polynomial1D_Pointer1(coeff, degree, varname) &
    & RESULT(ans)
    REAL(DFP), INTENT(IN) :: coeff(:)
      !! coefficient of each term
    INTEGER(I4B), INTENT(IN) :: degree(:)
      !! degree of each term, `SIZE(degree) = SIZE(coeff)`
    CHARACTER(*), INTENT(IN) :: varname
      !! name of the variable
    CLASS(Polynomial1D_), POINTER :: ans
      !! pointer to the new polynomial
  END FUNCTION func_Polynomial1D_Pointer1
END INTERFACE

INTERFACE Polynomial1D_Pointer
  MODULE PROCEDURE func_Polynomial1D_Pointer1
END INTERFACE Polynomial1D_Pointer

PUBLIC :: Polynomial1D_Pointer

!----------------------------------------------------------------------------
!                                              Deallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Deallocates the data of a polynomial
!
! Frees the degrees, the coefficients and the monomials of `obj`.
! It also clears the data of the parent type.
! The polynomial has no terms afterwards.
!
! `Polynomial1DDeallocate` is the generic name of this routine.
!
! Examples
!
! - [test 1](|classes|Polynomial1D/examples/Deallocate_test_1.F90)

INTERFACE
  MODULE SUBROUTINE func_Deallocate(obj)
    CLASS(Polynomial1D_), INTENT(INOUT) :: obj
    !! the polynomial to clear
  END SUBROUTINE func_Deallocate
END INTERFACE

INTERFACE Polynomial1DDeallocate
  MODULE PROCEDURE func_Deallocate
END INTERFACE Polynomial1DDeallocate

PUBLIC :: Polynomial1DDeallocate

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Finalizer of [[Polynomial1D_]]
!
! The compiler calls it when a polynomial goes out of scope.
! It calls `Deallocate` on `obj`.
!
! See also: [[func_Deallocate]]

INTERFACE
  MODULE SUBROUTINE func_Final(obj)
    TYPE(Polynomial1D_), INTENT(INOUT) :: obj
    !! the polynomial to finalize
  END SUBROUTINE func_Final
END INTERFACE

!----------------------------------------------------------------------------
!                                                            Eval@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Evaluates the polynomial at one point
!
! Returns the value `p(x)` of the polynomial at the point `x`.
! The function is elemental, so `x` can be an array.
!
! Changes:
!   - 2026-12-15: The function is elemental, it was recursive and pure
!
! Returns:
!   ans : REAL(DFP) - value of the polynomial at `x`
!
! Formula:
!   $$ ans = \sum_{i=1}^{n} c_i x^{d_i} $$
!
! Examples
!
! - [test 1](|classes|Polynomial1D/examples/EvalScalar_test_1.F90)
!
! See also: [[func_EvalVector]], [[func_EvalGradient]]

INTERFACE
  MODULE ELEMENTAL FUNCTION func_evalscalar(obj, x) RESULT(ans)
    CLASS(Polynomial1D_), INTENT(IN) :: obj
    !! the polynomial
    REAL(DFP), INTENT(IN) :: x
    !! evaluation point
    REAL(DFP) :: ans
    !! value of the polynomial at `x`
  END FUNCTION func_evalscalar
END INTERFACE

!----------------------------------------------------------------------------
!                                                            Eval@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Evaluates the polynomial at many points
!
! Returns the value of the polynomial at each entry of `x`.
!
! Returns:
!   ans : REAL(DFP) - vector with `ans(i) = p(x(i))`
!
! Examples
!
! - [test 1](|classes|Polynomial1D/examples/EvalVector_test_1.F90)
!
! See also: [[func_evalscalar]]

INTERFACE
  MODULE RECURSIVE PURE FUNCTION func_evalvector(obj, x) RESULT(ans)
    CLASS(Polynomial1D_), INTENT(IN) :: obj
    !! the polynomial
    REAL(DFP), INTENT(IN) :: x(:)
    !! evaluation points
    REAL(DFP) :: ans(SIZE(x))
    !! values of the polynomial, `ans(i) = p(x(i))`
  END FUNCTION func_evalvector
END INTERFACE

!----------------------------------------------------------------------------
!                                                   EvalGradient@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Evaluates the first derivative of the polynomial at a point
!
! Returns the value of the derivative `dp/dx` at the point `x`.
! It returns 0 if the polynomial has no terms.
! The function is elemental, so `x` can be an array.
!
! Changes:
!   - 2026-12-16: The result includes the coefficients of the terms
!   - 2026-12-15: The function is elemental, it was recursive and pure
!
! Returns:
!   ans : REAL(DFP) - value of the derivative at `x`
!
! Formula:
!   $$ ans = \sum_{i=1, d_i \neq 0}^{n} c_i d_i x^{d_i - 1} $$
!
! Examples
!
! - [test 1](|classes|Polynomial1D/examples/EvalGradient_test_1.F90)
!
! See also: [[func_Grad]], [[func_evalscalar]]

INTERFACE
  MODULE ELEMENTAL FUNCTION func_EvalGradient(obj, x) RESULT(ans)
    CLASS(Polynomial1D_), INTENT(IN) :: obj
    !! the polynomial
    REAL(DFP), INTENT(IN) :: x
    !! evaluation point of the derivative
    REAL(DFP) :: ans
    !! value of the derivative at `x`
  END FUNCTION func_EvalGradient
END INTERFACE

!----------------------------------------------------------------------------
!                                                            Grad@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Returns the derivative of the polynomial as a polynomial
!
! Returns a new polynomial equal to the first derivative of `obj`.
! It uses the same variable name as `obj`.
!
! Use `obj%Grad()` or `.Grad. obj`.
!
! If `obj` has no terms, the result is the zero polynomial.
!
! Changes:
!   - 2026-12-16: Terms with a negative degree get the right derivative
!   - 2026-12-16: An empty `obj` gives the zero polynomial
!
! Returns:
!   ans : [[Polynomial1D_]] - the derivative
!
! Examples
!
! - [test 1](|classes|Polynomial1D/examples/Grad_test_1.F90)
! - [test 2](|classes|Polynomial1D/examples/Grad_test_2.F90)
!
! See also: [[func_EvalGradient]]

INTERFACE
  MODULE RECURSIVE PURE FUNCTION func_Grad(obj) RESULT(ans)
    CLASS(Polynomial1D_), INTENT(IN) :: obj
    !! the polynomial
    TYPE(Polynomial1D_) :: ans
    !! the derivative of `obj`
  END FUNCTION func_Grad
END INTERFACE

!----------------------------------------------------------------------------
!                                                 GetStringForUID@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Returns the string that identifies the monomials of a polynomial
!
! Joins the UID strings of the monomials of `obj`, in the stored order.
! The stored order is increasing degree.
! The coefficients are not part of the string.
! If `obj` has no terms, the string is empty.
!
! Returns:
!   ans : String - the joined UID strings, for example `x^0x^2`
!
! Examples
!
! - [test 1](|classes|Polynomial1D/examples/GetStringForUID_test_1.F90)
!
! See also: [[func_GetDisplayString]]

INTERFACE
  MODULE ELEMENTAL FUNCTION func_GetStringForUID(obj) RESULT(ans)
    CLASS(Polynomial1D_), INTENT(IN) :: obj
    !! the polynomial
    TYPE(String) :: ans
    !! the UID string
  END FUNCTION func_GetStringForUID
END INTERFACE

!----------------------------------------------------------------------------
!                                                       GetDegree@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Returns the degrees of the monomials in the polynomial
!
! Returns one degree for each term of `obj`.
! This includes terms with a zero coefficient.
! If `obj` has no terms, it returns an array of size 0.
!
! Returns:
!   ans : INTEGER(I4B) allocatable array - the degrees, one per term
!
! Examples
!
! - [test 1](|classes|Polynomial1D/examples/GetDegree_test_1.F90)
!
! See also: [[func_GetCoeff]], [[func_GetOrder]]

INTERFACE
  MODULE PURE FUNCTION func_GetDegree(obj) RESULT(ans)
    CLASS(Polynomial1D_), INTENT(IN) :: obj
    !! the polynomial
    INTEGER(I4B), ALLOCATABLE :: ans(:)
    !! the degrees, `SIZE(ans)` is the number of terms
  END FUNCTION func_GetDegree
END INTERFACE

!----------------------------------------------------------------------------
!                                                 GetStringForUID@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Returns the polynomial as a printable string
!
! Writes each term as its coefficient followed by its monomial.
! A `+` separates a positive coefficient from the term before it.
! The string omits terms with a zero coefficient.
! If `obj` has no terms, the string is empty.
!
! Changes:
!   - 2026-12-16: The string no longer starts with `+`
!
! Returns:
!   ans : String - the printable form of `obj`
!
! Examples
!
! - [test 1](|classes|Polynomial1D/examples/GetDisplayString_test_1.F90)
! - [test 2](|classes|Polynomial1D/examples/GetDisplayString_test_2.F90)
!
! See also: [[func_Display]], [[func_GetStringForUID]]

INTERFACE
  MODULE FUNCTION func_GetDisplayString(obj) RESULT(ans)
    CLASS(Polynomial1D_), INTENT(IN) :: obj
    !! the polynomial
    TYPE(String) :: ans
    !! the printable form
  END FUNCTION func_GetDisplayString
END INTERFACE

!----------------------------------------------------------------------------
!                                                       GetCoeff@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Returns the coefficients of the polynomial
!
! Returns one coefficient for each term of `obj`.
! This includes zero coefficients.
! The order matches [[func_GetDegree]].
! If `obj` has no terms, it returns an array of size 0.
!
! Returns:
!   ans : REAL(DFP) allocatable array - the coefficients, one per term
!
! Examples
!
! - [test 1](|classes|Polynomial1D/examples/GetCoeff_test_1.F90)
!
! See also: [[func_GetDegree]]

INTERFACE
  MODULE PURE FUNCTION func_GetCoeff(obj) RESULT(ans)
    CLASS(Polynomial1D_), INTENT(IN) :: obj
    !! the polynomial
    REAL(DFP), ALLOCATABLE :: ans(:)
    !! the coefficients, `SIZE(ans)` is the number of terms
  END FUNCTION func_GetCoeff
END INTERFACE

!----------------------------------------------------------------------------
!                                                        GetOrder@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-07-27
! summary: Returns the order of the polynomial
!
! The order is the largest degree among the terms of `obj` with a nonzero
! coefficient.
! The order of the zero polynomial is 0.
! If `obj` has no terms, the order is also 0.
!
! @note
! The check for zero uses no tolerance.
! A term with a small coefficient from round-off still counts.
! @endnote
!
! Changes:
!   - 2026-12-16: Terms with a zero coefficient no longer count
!
! Returns:
!   ans : INTEGER(I4B) - the largest degree with a nonzero coefficient
!
! Examples
!
! - [test 1](|classes|Polynomial1D/examples/GetOrder_test_1.F90)
! - [test 2](|classes|Polynomial1D/examples/GetOrder_test_2.F90)
!
! See also: [[func_GetDegree]]

INTERFACE
  MODULE ELEMENTAL FUNCTION func_GetOrder(obj) RESULT(ans)
    CLASS(Polynomial1D_), INTENT(IN) :: obj
    !! the polynomial
    INTEGER(I4B) :: ans
    !! the largest degree with a nonzero coefficient
  END FUNCTION func_GetOrder
END INTERFACE

!----------------------------------------------------------------------------
!                                                          Display@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Prints the polynomial
!
! Prints `msg` and then the string from [[func_GetDisplayString]].
!
! Examples
!
! - [test 1](|classes|Polynomial1D/examples/Display_test_1.F90)
!
! See also: [[func_GetDisplayString]]

INTERFACE
  MODULE SUBROUTINE func_Display(obj, msg, unitno)
    CLASS(Polynomial1D_), INTENT(IN) :: obj
    !! the polynomial
    CHARACTER(*), INTENT(IN) :: msg
    !! message printed before the polynomial
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitno
    !! unit number of the output file; default is the current setting
    !! of `Display`
  END SUBROUTINE func_Display
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

#include "./include/Monomial1D_AddOperator.F90"
#include "./include/Monomial1D_SubtractOperator.F90"
#include "./include/Monomial1D_MultiplicationOperator.F90"
#include "./include/Polynomial1D_AddOperator.F90"
#include "./include/Polynomial1D_SubtractOperator.F90"
#include "./include/Polynomial1D_MultiplicationOperator.F90"
#include "./include/Polynomial1D_AssignOperator.F90"

END MODULE Polynomial1D_Class
