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

!----------------------------------------------------------------------------
!                                                       Add@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Adds a monomial and a polynomial and returns a polynomial
!
! Use it as `obj1 + obj2`.
! The result has the terms of `obj2` and one more term, the monomial
! with coefficient 1.
! The variable name comes from `obj1`.
!
! Returns:
!   ans : `Polynomial1D_` - the sum of `obj1` and `obj2`
!
! Examples
!
! - [test 1](|classes|Polynomial1D/examples/Add_test_1.F90)
!
! See also: [[func_Add_obj_mono]]

INTERFACE
  MODULE ELEMENTAL FUNCTION func_Add_mono_obj(obj1, obj2) RESULT(Ans)
    CLASS(Monomial1D_), INTENT(IN) :: obj1
    !! the monomial
    CLASS(Polynomial1D_), INTENT(IN) :: obj2
    !! the polynomial
    TYPE(Polynomial1D_) :: ans
    !! the sum
  END FUNCTION func_Add_mono_obj
END INTERFACE

!----------------------------------------------------------------------------
!                                                       Add@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Adds a polynomial and a monomial and returns a polynomial
!
! Use it as `obj1 + obj2`.
! The result has the terms of `obj1` and one more term, the monomial
! with coefficient 1.
! The variable name comes from `obj2`.
!
! Returns:
!   ans : `Polynomial1D_` - the sum of `obj1` and `obj2`
!
! Examples
!
! - [test 1](|classes|Polynomial1D/examples/Add_test_1.F90)
!
! See also: [[func_Add_mono_obj]]

INTERFACE
  MODULE ELEMENTAL FUNCTION func_Add_obj_mono(obj1, obj2) RESULT(Ans)
    CLASS(Polynomial1D_), INTENT(IN) :: obj1
    !! the polynomial
    CLASS(Monomial1D_), INTENT(IN) :: obj2
    !! the monomial
    TYPE(Polynomial1D_) :: ans
    !! the sum
  END FUNCTION func_Add_obj_mono
END INTERFACE

!----------------------------------------------------------------------------
!                                                       Add@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Adds two polynomials and returns a polynomial
!
! Use it as `obj1 + obj2`.
! The result has the terms of `obj1` followed by the terms of `obj2`.
! The variable name comes from `obj1`.
! An operand without terms counts as zero.
! If `obj1` has no terms, the variable name comes from `obj2`.
!
! Changes:
!   - 2026-12-16: The operands can be empty polynomials
!
! Returns:
!   ans : `Polynomial1D_` - the sum of `obj1` and `obj2`
!
! Examples
!
! - [test 1](|classes|Polynomial1D/examples/Add_test_1.F90)
! - [test 2](|classes|Polynomial1D/examples/Add_test_2.F90)
!
! See also: [[func_Add_mono_obj]]

INTERFACE
  MODULE ELEMENTAL FUNCTION func_Add_obj_obj(obj1, obj2) RESULT(Ans)
    CLASS(Polynomial1D_), INTENT(IN) :: obj1
    !! the first polynomial
    CLASS(Polynomial1D_), INTENT(IN) :: obj2
    !! the second polynomial
    TYPE(Polynomial1D_) :: ans
    !! the sum
  END FUNCTION func_Add_obj_obj
END INTERFACE

!----------------------------------------------------------------------------
!                                                       Add@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Adds a polynomial and an `Int8` number, returns a polynomial
!
! Use it as `obj1 + obj2`.
! The code converts the number `obj2` to a real and adds it as a
! constant term.
! If `obj1` has a term of degree 0, its coefficient grows by `obj2`.
! Otherwise the result gets a new term of degree 0 with coefficient `obj2`.
! The variable name comes from `obj1`.
!
! The functions `func_Add_obj_Int16`, `func_Add_obj_Int32` and
! `func_Add_obj_Int64` do the same for other integer kinds.
! `func_Add_obj_Real32` and `func_Add_obj_Real64` take reals.
!
! If `obj1` has no terms, the result is the constant `obj2`.
!
! Changes:
!   - 2026-12-16: `obj1` can be an empty polynomial
!
! Returns:
!   ans : `Polynomial1D_` - the sum of `obj1` and `obj2`
!
! Examples
!
! - [test 1](|classes|Polynomial1D/examples/Add_test_1.F90)
! - [test 2](|classes|Polynomial1D/examples/Add_test_2.F90)
!
! See also: [[func_Add_Int8_obj]]

INTERFACE
  MODULE ELEMENTAL FUNCTION func_Add_obj_Int8(obj1, obj2) RESULT(Ans)
    CLASS(Polynomial1D_), INTENT(IN) :: obj1
    !! the polynomial
    INTEGER(Int8), INTENT(IN) :: obj2
    !! the number to add
    TYPE(Polynomial1D_) :: ans
    !! the sum
  END FUNCTION func_Add_obj_Int8
END INTERFACE

!----------------------------------------------------------------------------
!                                                       Add@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Adds a polynomial and an `Int16` number, returns a polynomial
!
! Use it as `obj1 + obj2`.
! It works like [[func_Add_obj_Int8]] with an `Int16` number.
!
! Returns:
!   ans : `Polynomial1D_` - the sum of `obj1` and `obj2`
!
! Examples
!
! - [test 1](|classes|Polynomial1D/examples/Add_test_1.F90)
!
! See also: [[func_Add_obj_Int8]]

INTERFACE
  MODULE ELEMENTAL FUNCTION func_Add_obj_Int16(obj1, obj2) RESULT(Ans)
    CLASS(Polynomial1D_), INTENT(IN) :: obj1
    !! the polynomial
    INTEGER(Int16), INTENT(IN) :: obj2
    !! the number to add
    TYPE(Polynomial1D_) :: ans
    !! the sum
  END FUNCTION func_Add_obj_Int16
END INTERFACE

!----------------------------------------------------------------------------
!                                                       Add@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Adds a polynomial and an `Int32` number, returns a polynomial
!
! Use it as `obj1 + obj2`.
! It works like [[func_Add_obj_Int8]] with an `Int32` number.
!
! Returns:
!   ans : `Polynomial1D_` - the sum of `obj1` and `obj2`
!
! Examples
!
! - [test 1](|classes|Polynomial1D/examples/Add_test_1.F90)
!
! See also: [[func_Add_obj_Int8]]

INTERFACE
  MODULE ELEMENTAL FUNCTION func_Add_obj_Int32(obj1, obj2) RESULT(Ans)
    CLASS(Polynomial1D_), INTENT(IN) :: obj1
    !! the polynomial
    INTEGER(Int32), INTENT(IN) :: obj2
    !! the number to add
    TYPE(Polynomial1D_) :: ans
    !! the sum
  END FUNCTION func_Add_obj_Int32
END INTERFACE

!----------------------------------------------------------------------------
!                                                       Add@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Adds a polynomial and an `Int64` number, returns a polynomial
!
! Use it as `obj1 + obj2`.
! It works like [[func_Add_obj_Int8]] with an `Int64` number.
!
! Returns:
!   ans : `Polynomial1D_` - the sum of `obj1` and `obj2`
!
! Examples
!
! - [test 1](|classes|Polynomial1D/examples/Add_test_1.F90)
!
! See also: [[func_Add_obj_Int8]]

INTERFACE
  MODULE ELEMENTAL FUNCTION func_Add_obj_Int64(obj1, obj2) RESULT(Ans)
    CLASS(Polynomial1D_), INTENT(IN) :: obj1
    !! the polynomial
    INTEGER(Int64), INTENT(IN) :: obj2
    !! the number to add
    TYPE(Polynomial1D_) :: ans
    !! the sum
  END FUNCTION func_Add_obj_Int64
END INTERFACE

!----------------------------------------------------------------------------
!                                                       Add@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Adds a polynomial and a `Real32` number, returns a polynomial
!
! Use it as `obj1 + obj2`.
! It works like [[func_Add_obj_Int8]] with a `Real32` number.
!
! Returns:
!   ans : `Polynomial1D_` - the sum of `obj1` and `obj2`
!
! Examples
!
! - [test 1](|classes|Polynomial1D/examples/Add_test_1.F90)
!
! See also: [[func_Add_obj_Int8]]

INTERFACE
  MODULE ELEMENTAL FUNCTION func_Add_obj_Real32(obj1, obj2) RESULT(Ans)
    CLASS(Polynomial1D_), INTENT(IN) :: obj1
    !! the polynomial
    REAL(Real32), INTENT(IN) :: obj2
    !! the number to add
    TYPE(Polynomial1D_) :: ans
    !! the sum
  END FUNCTION func_Add_obj_Real32
END INTERFACE

!----------------------------------------------------------------------------
!                                                       Add@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Adds a polynomial and a `Real64` number, returns a polynomial
!
! Use it as `obj1 + obj2`.
! It works like [[func_Add_obj_Int8]] with a `Real64` number.
!
! Returns:
!   ans : `Polynomial1D_` - the sum of `obj1` and `obj2`
!
! Examples
!
! - [test 1](|classes|Polynomial1D/examples/Add_test_1.F90)
!
! See also: [[func_Add_obj_Int8]]

INTERFACE
  MODULE ELEMENTAL FUNCTION func_Add_obj_Real64(obj1, obj2) RESULT(Ans)
    CLASS(Polynomial1D_), INTENT(IN) :: obj1
    !! the polynomial
    REAL(Real64), INTENT(IN) :: obj2
    !! the number to add
    TYPE(Polynomial1D_) :: ans
    !! the sum
  END FUNCTION func_Add_obj_Real64
END INTERFACE

!----------------------------------------------------------------------------
!                                                       Add@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Adds an `Int8` number and a polynomial, returns a polynomial
!
! Use it as `obj1 + obj2`.
! The code converts the number `obj1` to a real and adds it as a
! constant term.
! If `obj2` has a term of degree 0, its coefficient grows by `obj1`.
! Otherwise the result gets a new term of degree 0 with coefficient `obj1`.
! The variable name comes from `obj2`.
!
! The functions `func_Add_Int16_obj`, `func_Add_Int32_obj` and
! `func_Add_Int64_obj` do the same for other integer kinds.
! `func_Add_Real32_obj` and `func_Add_Real64_obj` take reals.
!
! If `obj2` has no terms, the result is the constant `obj1`.
!
! Changes:
!   - 2026-12-16: `obj2` can be an empty polynomial
!
! Returns:
!   ans : `Polynomial1D_` - the sum of `obj1` and `obj2`
!
! Examples
!
! - [test 1](|classes|Polynomial1D/examples/Add_test_1.F90)
! - [test 2](|classes|Polynomial1D/examples/Add_test_2.F90)
!
! See also: [[func_Add_obj_Int8]]

INTERFACE
  MODULE ELEMENTAL FUNCTION func_Add_Int8_obj(obj1, obj2) RESULT(Ans)
    INTEGER(Int8), INTENT(IN) :: obj1
    !! the number to add
    CLASS(Polynomial1D_), INTENT(IN) :: obj2
    !! the polynomial
    TYPE(Polynomial1D_) :: ans
    !! the sum
  END FUNCTION func_Add_Int8_obj
END INTERFACE

!----------------------------------------------------------------------------
!                                                       Add@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Adds an `Int16` number and a polynomial, returns a polynomial
!
! Use it as `obj1 + obj2`.
! It works like [[func_Add_Int8_obj]] with an `Int16` number.
!
! Returns:
!   ans : `Polynomial1D_` - the sum of `obj1` and `obj2`
!
! Examples
!
! - [test 1](|classes|Polynomial1D/examples/Add_test_1.F90)
!
! See also: [[func_Add_Int8_obj]]

INTERFACE
  MODULE ELEMENTAL FUNCTION func_Add_Int16_obj(obj1, obj2) RESULT(Ans)
    INTEGER(Int16), INTENT(IN) :: obj1
    !! the number to add
    CLASS(Polynomial1D_), INTENT(IN) :: obj2
    !! the polynomial
    TYPE(Polynomial1D_) :: ans
    !! the sum
  END FUNCTION func_Add_Int16_obj
END INTERFACE

!----------------------------------------------------------------------------
!                                                       Add@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Adds an `Int32` number and a polynomial, returns a polynomial
!
! Use it as `obj1 + obj2`.
! It works like [[func_Add_Int8_obj]] with an `Int32` number.
!
! Returns:
!   ans : `Polynomial1D_` - the sum of `obj1` and `obj2`
!
! Examples
!
! - [test 1](|classes|Polynomial1D/examples/Add_test_1.F90)
!
! See also: [[func_Add_Int8_obj]]

INTERFACE
  MODULE ELEMENTAL FUNCTION func_Add_Int32_obj(obj1, obj2) RESULT(Ans)
    INTEGER(Int32), INTENT(IN) :: obj1
    !! the number to add
    CLASS(Polynomial1D_), INTENT(IN) :: obj2
    !! the polynomial
    TYPE(Polynomial1D_) :: ans
    !! the sum
  END FUNCTION func_Add_Int32_obj
END INTERFACE

!----------------------------------------------------------------------------
!                                                       Add@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Adds an `Int64` number and a polynomial, returns a polynomial
!
! Use it as `obj1 + obj2`.
! It works like [[func_Add_Int8_obj]] with an `Int64` number.
!
! Returns:
!   ans : `Polynomial1D_` - the sum of `obj1` and `obj2`
!
! Examples
!
! - [test 1](|classes|Polynomial1D/examples/Add_test_1.F90)
!
! See also: [[func_Add_Int8_obj]]

INTERFACE
  MODULE ELEMENTAL FUNCTION func_Add_Int64_obj(obj1, obj2) RESULT(Ans)
    INTEGER(Int64), INTENT(IN) :: obj1
    !! the number to add
    CLASS(Polynomial1D_), INTENT(IN) :: obj2
    !! the polynomial
    TYPE(Polynomial1D_) :: ans
    !! the sum
  END FUNCTION func_Add_Int64_obj
END INTERFACE

!----------------------------------------------------------------------------
!                                                       Add@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Adds a `Real32` number and a polynomial, returns a polynomial
!
! Use it as `obj1 + obj2`.
! It works like [[func_Add_Int8_obj]] with a `Real32` number.
!
! Returns:
!   ans : `Polynomial1D_` - the sum of `obj1` and `obj2`
!
! Examples
!
! - [test 1](|classes|Polynomial1D/examples/Add_test_1.F90)
!
! See also: [[func_Add_Int8_obj]]

INTERFACE
  MODULE ELEMENTAL FUNCTION func_Add_Real32_obj(obj1, obj2) RESULT(Ans)
    REAL(Real32), INTENT(IN) :: obj1
    !! the number to add
    CLASS(Polynomial1D_), INTENT(IN) :: obj2
    !! the polynomial
    TYPE(Polynomial1D_) :: ans
    !! the sum
  END FUNCTION func_Add_Real32_obj
END INTERFACE

!----------------------------------------------------------------------------
!                                                       Add@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Adds a `Real64` number and a polynomial, returns a polynomial
!
! Use it as `obj1 + obj2`.
! It works like [[func_Add_Int8_obj]] with a `Real64` number.
!
! Returns:
!   ans : `Polynomial1D_` - the sum of `obj1` and `obj2`
!
! Examples
!
! - [test 1](|classes|Polynomial1D/examples/Add_test_1.F90)
!
! See also: [[func_Add_Int8_obj]]

INTERFACE
  MODULE ELEMENTAL FUNCTION func_Add_Real64_obj(obj1, obj2) RESULT(Ans)
    REAL(Real64), INTENT(IN) :: obj1
    !! the number to add
    CLASS(Polynomial1D_), INTENT(IN) :: obj2
    !! the polynomial
    TYPE(Polynomial1D_) :: ans
    !! the sum
  END FUNCTION func_Add_Real64_obj
END INTERFACE
