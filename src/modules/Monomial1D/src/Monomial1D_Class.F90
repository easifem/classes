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

MODULE Monomial1D_Class
USE AbstractBasis_Class, ONLY: AbstractBasis1D_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE String_Class, ONLY: String
IMPLICIT NONE
PRIVATE

!----------------------------------------------------------------------------
!                                                                Monomial1D_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: One-dimensional monomial $x^n$
!
! `Monomial1D_` stores a monomial of one variable. It extends
! `AbstractBasis1D_`, which holds the variable name.
! Its one own component is the degree `n`, which is 0 by default.

TYPE, EXTENDS(AbstractBasis1D_) :: Monomial1D_
  PRIVATE
  INTEGER(I4B) :: degree = 0
  !! degree `n` of the monomial
CONTAINS
    !!
    !! @ConstructorMethods
    !!
  PROCEDURE, PUBLIC, PASS(obj) :: Initiate => func_Initiate
    !! Initiate the monomial
  PROCEDURE, PUBLIC, PASS(obj) :: DEALLOCATE => func_Deallocate
  FINAL :: func_Final
    !!
    !! @GetMethods
    !!
  PROCEDURE, PUBLIC, PASS(obj) :: EvalScalar => func_EvalScalar
  PROCEDURE, PUBLIC, PASS(obj) :: EvalVector => func_EvalVector
  PROCEDURE, PUBLIC, PASS(obj) :: EvalGradient => func_EvalGradient
  PROCEDURE, PUBLIC, PASS(obj) :: Grad => func_Grad
  GENERIC, PUBLIC :: OPERATOR(.Grad.) => Grad
  PROCEDURE, PUBLIC, PASS(obj) :: GetStringForUID => func_GetStringForUID
  PROCEDURE, PUBLIC, PASS(obj) :: GetDegree => func_GetDegree
  PROCEDURE, PUBLIC, PASS(obj) :: GetDisplayString => &
    & func_GetDisplayString
  PROCEDURE, PUBLIC, PASS(obj) :: GetCoeff => &
    & func_GetCoeff
    !!
    !! @IOMethods
    !!
  PROCEDURE, PUBLIC, PASS(obj) :: Display => func_Display
    !!
    !! @OperatorMethods
    !!
    !! OPERATOR(*)
    !!
  PROCEDURE, PUBLIC, PASS(obj1) :: MultiplicationObjObj => &
    & func_Multiplication_obj_obj
  GENERIC, PUBLIC :: OPERATOR(*) => MultiplicationObjObj
    !!
    !! @AssignmentMethods
    !!
  PROCEDURE, PUBLIC, PASS(obj) :: AssignObjObj => func_AssignObjObj
  GENERIC, PUBLIC :: ASSIGNMENT(=) => AssignObjObj
END TYPE Monomial1D_

PUBLIC :: Monomial1D_

!----------------------------------------------------------------------------
!                                                         Monomial1DPointer_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Pointer wrapper for `Monomial1D_`
!
! Use it to build arrays of pointers to monomials.

TYPE :: Monomial1DPointer_
  CLASS(Monomial1D_), POINTER :: ptr => NULL()
  !! pointer to a monomial
END TYPE Monomial1DPointer_

PUBLIC :: Monomial1DPointer_

!----------------------------------------------------------------------------
!                                                Initiate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Sets the monomial $x^{degree}$
!
! Sets the degree and the variable name of `obj`.
! It also builds the unique identifier of the monomial from them.
!
! Examples
!
! - [test 1](|classes|Monomial1D/examples/Initiate_test_1.F90)
!
! See also: [[func_Monomial1D1]], [[Monomial1D_:Deallocate]]

INTERFACE
  MODULE ELEMENTAL SUBROUTINE func_Initiate(obj, degree, varname)
    CLASS(Monomial1D_), INTENT(INOUT) :: obj
    !! the monomial to set
    INTEGER(I4B), INTENT(IN) :: degree
    !! degree of the monomial
    CHARACTER(LEN=*), INTENT(IN) :: varname
    !! name of the variable, for example `"x"`
  END SUBROUTINE func_Initiate
END INTERFACE

!----------------------------------------------------------------------------
!                                             Monomial1D@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Returns the monomial $x^{degree}$
!
! This is the function form of `Initiate`. The generic name is
! `Monomial1D`.
!
! Examples
!
! - [test 1](|classes|Monomial1D/examples/Monomial1D_test_1.F90)
!
! See also: [[Monomial1D_:Initiate]], [[func_Monomial1D_Pointer1]]

INTERFACE
  MODULE ELEMENTAL FUNCTION func_Monomial1D1(degree, varname) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: degree
    !! degree of the monomial
    CHARACTER(LEN=*), INTENT(IN) :: varname
    !! name of the variable, for example `"x"`
    TYPE(Monomial1D_) :: ans
    !! the monomial
  END FUNCTION func_Monomial1D1
END INTERFACE

INTERFACE Monomial1D
  MODULE PROCEDURE func_Monomial1D1
END INTERFACE Monomial1D

PUBLIC :: Monomial1D

!----------------------------------------------------------------------------
!                                     Monomial1D_Pointer@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Returns a pointer to a new monomial
!
! Allocates a new `Monomial1D_` object and sets it to $x^{degree}$.
! The caller owns the pointer and must deallocate it.
!
! Examples
!
! - [test 1](|classes|Monomial1D/examples/Monomial1D_Pointer_test_1.F90)
!
! See also: [[Monomial1D_:Initiate]], [[func_Monomial1D1]]

INTERFACE
  MODULE FUNCTION func_Monomial1D_Pointer1(degree, varname) &
    & RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: degree
    !! degree of the monomial
    CHARACTER(LEN=*), INTENT(IN) :: varname
    !! name of the variable, for example `"x"`
    CLASS(Monomial1D_), POINTER :: ans
    !! pointer to the new monomial
  END FUNCTION func_Monomial1D_Pointer1
END INTERFACE

INTERFACE Monomial1D_Pointer
  MODULE PROCEDURE func_Monomial1D_Pointer1
END INTERFACE Monomial1D_Pointer

PUBLIC :: Monomial1D_Pointer

!----------------------------------------------------------------------------
!                                              Deallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Resets the monomial to its empty state
!
! Clears the data inherited from `AbstractBasis1D_` and sets the degree
! to 0.
!
! Examples
!
! - [test 1](|classes|Monomial1D/examples/Deallocate_test_1.F90)
!
! See also: [[Monomial1D_:Initiate]]

INTERFACE
  MODULE SUBROUTINE func_Deallocate(obj)
    CLASS(Monomial1D_), INTENT(INOUT) :: obj
    !! the monomial to reset
  END SUBROUTINE func_Deallocate
END INTERFACE

INTERFACE Monomial1DDeallocate
  MODULE PROCEDURE func_Deallocate
END INTERFACE Monomial1DDeallocate

PUBLIC :: Monomial1DDeallocate

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Finalizer of `Monomial1D_`
!
! Fortran calls this routine when it destroys a `Monomial1D_` object.
! It calls `Deallocate` on the object.
!
! See also: [[Monomial1D_:Deallocate]]

INTERFACE
  MODULE SUBROUTINE func_Final(obj)
    TYPE(Monomial1D_), INTENT(INOUT) :: obj
    !! the monomial to finalize
  END SUBROUTINE func_Final
END INTERFACE

!----------------------------------------------------------------------------
!                                                            Eval@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Evaluates the monomial at a scalar point
!
! Returns `x**n`, where `n` is the degree of the monomial.
! The function is elemental, so `x` can be an array.
!
! Changes:
!   - 2026-12-15: The function is elemental, it was recursive and pure
!
! Examples
!
! - [test 1](|classes|Monomial1D/examples/EvalScalar_test_1.F90)
!
! See also: [[Monomial1D_:EvalVector]]

INTERFACE
  MODULE ELEMENTAL FUNCTION func_evalscalar(obj, x) RESULT(ans)
    CLASS(Monomial1D_), INTENT(IN) :: obj
    !! the monomial
    REAL(DFP), INTENT(IN) :: x
    !! point at which to evaluate the monomial
    REAL(DFP) :: ans
    !! value of the monomial at `x`
  END FUNCTION func_evalscalar
END INTERFACE

!----------------------------------------------------------------------------
!                                                            Eval@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Evaluates the monomial at a vector of points
!
! Returns `x**n` for each entry of `x`, where `n` is the degree.
!
! Examples
!
! - [test 1](|classes|Monomial1D/examples/EvalVector_test_1.F90)
!
! See also: [[Monomial1D_:EvalScalar]]

INTERFACE
  MODULE PURE FUNCTION func_evalvector(obj, x) RESULT(ans)
    CLASS(Monomial1D_), INTENT(IN) :: obj
    !! the monomial
    REAL(DFP), INTENT(IN) :: x(:)
    !! points at which to evaluate the monomial
    REAL(DFP) :: ans(SIZE(x))
    !! values of the monomial, same size as `x`
  END FUNCTION func_evalvector
END INTERFACE

!----------------------------------------------------------------------------
!                                                   EvalGradient@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Evaluates the derivative of the monomial at a scalar point
!
! Returns the derivative $df/dx$ of the monomial at the point `x`.
! If the degree is zero, the result is 0.
! The degree can be negative, then `x` must not be zero.
! The function is elemental, so `x` can be an array.
!
! Changes:
!   - 2026-12-15: The function is elemental, it was recursive and pure
!   - 2026-12-15: It returns the derivative for a negative degree, it
!     returned 0
!
! Formula:
!   $$ \frac{d}{dx} x^n = n x^{n-1} $$
!
! Examples
!
! - [test 1](|classes|Monomial1D/examples/EvalGradient_test_1.F90)
! - [test 2](|classes|Monomial1D/examples/EvalGradient_test_2.F90)
!
! See also: [[Monomial1D_:EvalScalar]], [[Monomial1D_:Grad]]

INTERFACE
  MODULE ELEMENTAL FUNCTION func_EvalGradient(obj, x) RESULT(ans)
    CLASS(Monomial1D_), INTENT(IN) :: obj
    !! the monomial
    REAL(DFP), INTENT(IN) :: x
    !! point at which to evaluate the derivative
    REAL(DFP) :: ans
    !! value of the derivative at `x`
  END FUNCTION func_EvalGradient
END INTERFACE

!----------------------------------------------------------------------------
!                                                            Grad@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Returns the derivative of the monomial as a monomial
!
! The derivative of $x^n$ is $n x^{n-1}$.
! This function returns the monomial $x^{n-1}$ and drops the factor
! `n`.
! If the degree is zero, it returns $x^0$.
! The result keeps the variable name of `obj`.
!
! Use `obj%Grad()` or `.Grad. obj`.
!
! @note
! Use [[Monomial1D_:EvalGradient]] to get the value of the derivative,
! including the factor `n`.
! @endnote
!
! Changes:
!   - 2026-12-15: It returns $x^{n-1}$ for a negative degree, it
!     returned $x^0$
!
! Examples
!
! - [test 1](|classes|Monomial1D/examples/Grad_test_1.F90)
! - [test 2](|classes|Monomial1D/examples/Grad_test_2.F90)
!
! See also: [[Monomial1D_:EvalGradient]]

INTERFACE
  MODULE ELEMENTAL FUNCTION func_Grad(obj) RESULT(ans)
    CLASS(Monomial1D_), INTENT(IN) :: obj
    !! the monomial
    TYPE(Monomial1D_) :: ans
    !! the monomial $x^{n-1}$, or $x^0$ if `n` is zero
  END FUNCTION func_Grad
END INTERFACE

!----------------------------------------------------------------------------
!                                                 GetStringForUID@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Returns a string that identifies the monomial
!
! The string is the variable name, then `^`, then the degree.
! For example, it is `x^3` for the monomial $x^3$.
!
! Examples
!
! - [test 1](|classes|Monomial1D/examples/GetStringForUID_test_1.F90)
!
! See also: [[Monomial1D_:GetDisplayString]]

INTERFACE
  MODULE ELEMENTAL FUNCTION func_GetStringForUID(obj) RESULT(ans)
    CLASS(Monomial1D_), INTENT(IN) :: obj
    !! the monomial
    TYPE(String) :: ans
    !! the identifying string, for example `x^3`
  END FUNCTION func_GetStringForUID
END INTERFACE

!----------------------------------------------------------------------------
!                                                       GetDegree@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Returns the degree of the monomial
!
! Examples
!
! - [test 1](|classes|Monomial1D/examples/GetDegree_test_1.F90)

INTERFACE
  MODULE ELEMENTAL FUNCTION func_GetDegree(obj) RESULT(ans)
    CLASS(Monomial1D_), INTENT(IN) :: obj
    !! the monomial
    INTEGER(I4B) :: ans
    !! the degree `n` of the monomial $x^n$
  END FUNCTION func_GetDegree
END INTERFACE

!----------------------------------------------------------------------------
!                                                 GetStringForUID@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Returns the string used to display the monomial
!
! The string is the variable name, then `^`, then the degree.
! For example, it is `x^3` for the monomial $x^3$.
!
! Examples
!
! - [test 1](|classes|Monomial1D/examples/GetDisplayString_test_1.F90)
!
! See also: [[Monomial1D_:Display]]

INTERFACE
  MODULE ELEMENTAL FUNCTION func_GetDisplayString(obj) RESULT(ans)
    CLASS(Monomial1D_), INTENT(IN) :: obj
    !! the monomial
    TYPE(String) :: ans
    !! the string to display, for example `x^3`
  END FUNCTION func_GetDisplayString
END INTERFACE

!----------------------------------------------------------------------------
!                                                       GetCoeff@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Returns the coefficient of the monomial
!
! The coefficient of a monomial is always 1.
!
! Examples
!
! - [test 1](|classes|Monomial1D/examples/GetCoeff_test_1.F90)

INTERFACE
  MODULE ELEMENTAL FUNCTION func_GetCoeff(obj) RESULT(ans)
    CLASS(Monomial1D_), INTENT(IN) :: obj
    !! the monomial
    REAL(DFP) :: ans
    !! the coefficient, always 1
  END FUNCTION func_GetCoeff
END INTERFACE

!----------------------------------------------------------------------------
!                                                          Display@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Displays the monomial
!
! Prints the message `msg` and then the monomial, for example `x^3`.
! If `unitno` is absent, it uses the default unit of `Display`.
!
! Examples
!
! - [test 1](|classes|Monomial1D/examples/Display_test_1.F90)
!
! See also: [[Monomial1D_:GetDisplayString]]

INTERFACE
  MODULE SUBROUTINE func_Display(obj, msg, unitno)
    CLASS(Monomial1D_), INTENT(IN) :: obj
    !! the monomial
    CHARACTER(LEN=*), INTENT(IN) :: msg
    !! message printed before the monomial
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitno
    !! unit number of the output
  END SUBROUTINE func_Display
END INTERFACE

!----------------------------------------------------------------------------
!                                             Multiplication@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Multiplies two monomials
!
! Use it as `obj1 * obj2`.
! The result is a monomial whose degree is the sum of the two degrees.
! It takes the variable name of `obj1`.
! The function is elemental, so the operands can be arrays.
!
! @note
! Both monomials must have the same variable name.
! A debug build raises an error when the names differ.
! @endnote
!
! Changes:
!   - 2026-12-15: A debug build checks the variable names
!   - 2026-12-15: The function is impure, it was pure
!
! Formula:
!   $$ x^m x^n = x^{m+n} $$
!
! Examples
!
! - [test 1](|classes|Monomial1D/examples/Multiplication_test_1.F90)
! - [test 2](|classes|Monomial1D/examples/Multiplication_test_2.F90)

INTERFACE
  MODULE IMPURE ELEMENTAL FUNCTION func_Multiplication_obj_obj(obj1, obj2) &
    & RESULT(ans)
    CLASS(Monomial1D_), INTENT(IN) :: obj1
    !! the first monomial
    CLASS(Monomial1D_), INTENT(IN) :: obj2
    !! the second monomial
    TYPE(Monomial1D_) :: ans
    !! the product
  END FUNCTION func_Multiplication_obj_obj
END INTERFACE

!----------------------------------------------------------------------------
!                                                      Assign@AssignMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Copies one monomial into another
!
! Use it as `obj = obj2`.
! It copies the degree, the variable name and the unique id.
!
! Examples
!
! - [test 1](|classes|Monomial1D/examples/AssignObjObj_test_1.F90)
!
! See also: [[func_AssignObjVecObjVec]]

INTERFACE
  MODULE PURE SUBROUTINE func_AssignObjObj(obj, obj2)
    CLASS(Monomial1D_), INTENT(INOUT) :: obj
    !! the copy
    CLASS(Monomial1D_), INTENT(IN) :: obj2
    !! the monomial to copy
  END SUBROUTINE func_AssignObjObj
END INTERFACE

!----------------------------------------------------------------------------
!                                                      Assign@AssignMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Copies a vector of monomials into another vector
!
! Use it as `obj = obj2`, where `obj` is a `CLASS` allocatable vector.
! On return, `obj` has the size and the dynamic type of `obj2`.
! The old content of `obj` is lost.
!
! Changes:
!   - 2026-12-15: The routine copies the vector, it called itself
!     without end
!   - 2026-12-15: `obj` gets the dynamic type of `obj2`
!
! Examples
!
! - [test 1](|classes|Monomial1D/examples/AssignObjVecObjVec_test_1.F90)
!
! See also: [[func_AssignObjObj]]

INTERFACE
  MODULE PURE SUBROUTINE func_AssignObjVecObjVec(obj, obj2)
    CLASS(Monomial1D_), ALLOCATABLE, INTENT(INOUT) :: obj(:)
    !! the copy, it has the size of `obj2` on return
    CLASS(Monomial1D_), INTENT(IN) :: obj2(:)
    !! the monomials to copy
  END SUBROUTINE func_AssignObjVecObjVec
END INTERFACE

INTERFACE ASSIGNMENT(=)
  MODULE PROCEDURE func_AssignObjVecObjVec
END INTERFACE ASSIGNMENT(=)

PUBLIC :: ASSIGNMENT(=)

!----------------------------------------------------------------------------
!                                                  Monomials1D@BasisMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-12
! summary: Generates the monomials from $x^0$ to $x^{order}$
!
! Returns a vector of `order + 1` monomials.
! The `i`-th entry is the monomial of degree `i - 1`.
! Every monomial uses the variable name `varname`.
!
! Examples
!
! - [test 1](|classes|Monomial1D/examples/Monomials1D_test_1.F90)
!
! See also: [[Monomial1D_:Initiate]]

INTERFACE
  MODULE PURE FUNCTION func_Monomials1D(order, varname) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: order
    !! highest degree, the result has `order + 1` entries
    CHARACTER(LEN=*), INTENT(IN) :: varname
    !! name of the variable, for example `"x"`
    TYPE(Monomial1D_), ALLOCATABLE :: ans(:)
    !! monomials of degree 0, 1, ..., `order`
  END FUNCTION func_Monomials1D
END INTERFACE

INTERFACE Monomials1D
  MODULE PROCEDURE func_Monomials1D
END INTERFACE Monomials1D

PUBLIC :: Monomials1D

!----------------------------------------------------------------------------
!                                              EvenMonomials1D@BasisMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-12
! summary: Generates the even-degree monomials up to degree `order`
!
! Returns a vector of the monomials $x^0, x^2, x^4, \ldots$.
! The highest degree is `order` when `order` is even.
! It is `order - 1` when `order` is odd.
! The `i`-th entry is the monomial of degree `2 * (i - 1)`.
! The result has `order / 2 + 1` entries.
! Every monomial uses the variable name `varname`.
!
! Examples
!
! - [test 1](|classes|Monomial1D/examples/EvenMonomials1D_test_1.F90)
!
! See also: [[Monomials1D]], [[OddMonomials1D]]

INTERFACE
  MODULE PURE FUNCTION func_EvenMonomials1D(order, varname) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: order
    !! highest degree allowed, zero or larger
    CHARACTER(LEN=*), INTENT(IN) :: varname
    !! name of the variable, for example `"x"`
    TYPE(Monomial1D_), ALLOCATABLE :: ans(:)
    !! monomials of degree 0, 2, 4, ...
  END FUNCTION func_EvenMonomials1D
END INTERFACE

INTERFACE EvenMonomials1D
  MODULE PROCEDURE func_EvenMonomials1D
END INTERFACE EvenMonomials1D

PUBLIC :: EvenMonomials1D

!----------------------------------------------------------------------------
!                                              OddMonomials1D@BasisMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-12
! summary: Generates the odd-degree monomials up to degree `order`
!
! Returns a vector of the monomials $x^1, x^3, x^5, \ldots$.
! The highest degree is `order` when `order` is odd.
! It is `order - 1` when `order` is even.
! The `i`-th entry is the monomial of degree `2 * i - 1`.
! The result has `(order + 1) / 2` entries.
! It is empty when `order` is zero.
! Every monomial uses the variable name `varname`.
!
! Examples
!
! - [test 1](|classes|Monomial1D/examples/OddMonomials1D_test_1.F90)
!
! See also: [[Monomials1D]], [[EvenMonomials1D]]

INTERFACE
  MODULE PURE FUNCTION func_OddMonomials1D(order, varname) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: order
    !! highest degree allowed, zero or larger
    CHARACTER(LEN=*), INTENT(IN) :: varname
    !! name of the variable, for example `"x"`
    TYPE(Monomial1D_), ALLOCATABLE :: ans(:)
    !! monomials of degree 1, 3, 5, ...
  END FUNCTION func_OddMonomials1D
END INTERFACE

INTERFACE OddMonomials1D
  MODULE PROCEDURE func_OddMonomials1D
END INTERFACE OddMonomials1D

PUBLIC :: OddMonomials1D

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE Monomial1D_Class
