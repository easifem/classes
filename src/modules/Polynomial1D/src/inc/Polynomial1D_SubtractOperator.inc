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

!----------------------------------------------------------------------------
!                                                  Subtract@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Subtracts a polynomial from a monomial, returns a polynomial
!
! Use it as `obj1 - obj2`.
! The result has the terms of `obj2` with their coefficients negated.
! It has one more term of degree `obj1%getDegree()` with coefficient 1.
! The result takes the variable name of `obj1`.
!
! Returns:
!   ans : `Polynomial1D_` - the difference of `obj1` and `obj2`
!
! Examples
!
! - [test 1](|classes|Polynomial1D/examples/Subtract_test_1.F90)

INTERFACE
MODULE ELEMENTAL FUNCTION func_Subtract_mono_obj( obj1, obj2 ) RESULT( Ans )
  CLASS( Monomial1D_ ), INTENT( IN ) :: obj1
  !! the monomial to subtract from
  CLASS( Polynomial1D_ ), INTENT( IN ) :: obj2
  !! the polynomial to subtract
  TYPE( Polynomial1D_ ) :: ans
  !! the difference
END FUNCTION func_Subtract_mono_obj
END INTERFACE

!----------------------------------------------------------------------------
!                                                  Subtract@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Subtracts a monomial from a polynomial, returns a polynomial
!
! Use it as `obj1 - obj2`.
! The result has the terms of `obj1`.
! It has one more term of degree `obj2%getDegree()` with coefficient -1.
! The result takes the variable name of `obj2`.
!
! Returns:
!   ans : `Polynomial1D_` - the difference of `obj1` and `obj2`
!
! Examples
!
! - [test 1](|classes|Polynomial1D/examples/Subtract_test_1.F90)

INTERFACE
MODULE ELEMENTAL FUNCTION func_Subtract_obj_mono( obj1, obj2 ) RESULT( Ans )
  CLASS( Polynomial1D_ ), INTENT( IN ) :: obj1
  !! the polynomial to subtract from
  CLASS( Monomial1D_ ), INTENT( IN ) :: obj2
  !! the monomial to subtract
  TYPE( Polynomial1D_ ) :: ans
  !! the difference
END FUNCTION func_Subtract_obj_mono
END INTERFACE

!----------------------------------------------------------------------------
!                                                  Subtract@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Subtracts two polynomials, returns a polynomial
!
! Use it as `obj1 - obj2`.
! The result has the terms of `obj1`, followed by the terms of `obj2`
! with their coefficients negated.
! The result takes the variable name of `obj1`.
! An operand without terms counts as zero.
! If `obj1` has no terms, the variable name comes from `obj2`.
!
! Changes:
!   - 2026-12-16: The operands can be empty polynomials
!
! Returns:
!   ans : `Polynomial1D_` - the difference of `obj1` and `obj2`
!
! Examples
!
! - [test 2](|classes|Polynomial1D/examples/Subtract_test_2.F90)
! - [test 4](|classes|Polynomial1D/examples/Subtract_test_4.F90)

INTERFACE
MODULE ELEMENTAL FUNCTION func_Subtract_obj_obj( obj1, obj2 ) RESULT( Ans )
  CLASS( Polynomial1D_ ), INTENT( IN ) :: obj1
  !! the polynomial to subtract from
  CLASS( Polynomial1D_ ), INTENT( IN ) :: obj2
  !! the polynomial to subtract
  TYPE( Polynomial1D_ ) :: ans
  !! the difference
END FUNCTION func_Subtract_obj_obj
END INTERFACE

!----------------------------------------------------------------------------
!                                                  Subtract@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Subtracts an `Int8` number from a polynomial, returns a polynomial
!
! Use it as `obj1 - obj2`.
! The code converts the number `obj2` to a real.
! If `obj1` has a term of degree 0, the code subtracts `obj2` from
! its coefficient.
! Otherwise the result gets a new term of degree 0 with coefficient
! `-obj2`.
!
! The functions `func_Subtract_obj_Int16`, `func_Subtract_obj_Int32`
! and `func_Subtract_obj_Int64` do the same for other integer kinds.
! `func_Subtract_obj_Real32` and `func_Subtract_obj_Real64` take reals.
!
! If `obj1` has no terms, the result is the constant `-obj2`.
!
! Changes:
!   - 2026-12-16: `obj1` can be an empty polynomial
!
! Returns:
!   ans : `Polynomial1D_` - the difference of `obj1` and `obj2`
!
! Examples
!
! - [test 1](|classes|Polynomial1D/examples/Subtract_test_1.F90)
! - [test 4](|classes|Polynomial1D/examples/Subtract_test_4.F90)

INTERFACE
MODULE ELEMENTAL FUNCTION func_Subtract_obj_Int8( obj1, obj2 ) RESULT( Ans )
  CLASS( Polynomial1D_ ), INTENT( IN ) :: obj1
  !! the polynomial to subtract from
  INTEGER( Int8 ), INTENT( IN ) :: obj2
  !! the number to subtract
  TYPE( Polynomial1D_ ) :: ans
  !! the difference
END FUNCTION func_Subtract_obj_Int8
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Subtracts an `Int16` number from a polynomial, returns a polynomial
!
! Use it as `obj1 - obj2`.
! It works like [[func_Subtract_obj_Int8]] with an `Int16` number.
!
! Returns:
!   ans : `Polynomial1D_` - the difference of `obj1` and `obj2`
!
! Examples
!
! - [test 1](|classes|Polynomial1D/examples/Subtract_test_1.F90)
!
! See also: [[func_Subtract_obj_Int8]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Subtract_obj_Int16( obj1, obj2 ) RESULT( Ans )
  CLASS( Polynomial1D_ ), INTENT( IN ) :: obj1
  !! the polynomial to subtract from
  INTEGER( Int16 ), INTENT( IN ) :: obj2
  !! the number to subtract
  TYPE( Polynomial1D_ ) :: ans
  !! the difference
END FUNCTION func_Subtract_obj_Int16
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Subtracts an `Int32` number from a polynomial, returns a polynomial
!
! Use it as `obj1 - obj2`.
! It works like [[func_Subtract_obj_Int8]] with an `Int32` number.
!
! Returns:
!   ans : `Polynomial1D_` - the difference of `obj1` and `obj2`
!
! Examples
!
! - [test 1](|classes|Polynomial1D/examples/Subtract_test_1.F90)
!
! See also: [[func_Subtract_obj_Int8]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Subtract_obj_Int32( obj1, obj2 ) RESULT( Ans )
  CLASS( Polynomial1D_ ), INTENT( IN ) :: obj1
  !! the polynomial to subtract from
  INTEGER( Int32 ), INTENT( IN ) :: obj2
  !! the number to subtract
  TYPE( Polynomial1D_ ) :: ans
  !! the difference
END FUNCTION func_Subtract_obj_Int32
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Subtracts an `Int64` number from a polynomial, returns a polynomial
!
! Use it as `obj1 - obj2`.
! It works like [[func_Subtract_obj_Int8]] with an `Int64` number.
!
! Returns:
!   ans : `Polynomial1D_` - the difference of `obj1` and `obj2`
!
! Examples
!
! - [test 1](|classes|Polynomial1D/examples/Subtract_test_1.F90)
!
! See also: [[func_Subtract_obj_Int8]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Subtract_obj_Int64( obj1, obj2 ) RESULT( Ans )
  CLASS( Polynomial1D_ ), INTENT( IN ) :: obj1
  !! the polynomial to subtract from
  INTEGER( Int64 ), INTENT( IN ) :: obj2
  !! the number to subtract
  TYPE( Polynomial1D_ ) :: ans
  !! the difference
END FUNCTION func_Subtract_obj_Int64
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Subtracts a `Real32` number from a polynomial, returns a polynomial
!
! Use it as `obj1 - obj2`.
! It works like [[func_Subtract_obj_Int8]] with a `Real32` number.
!
! Returns:
!   ans : `Polynomial1D_` - the difference of `obj1` and `obj2`
!
! Examples
!
! - [test 1](|classes|Polynomial1D/examples/Subtract_test_1.F90)
!
! See also: [[func_Subtract_obj_Int8]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Subtract_obj_Real32( obj1, obj2 ) RESULT( Ans )
  CLASS( Polynomial1D_ ), INTENT( IN ) :: obj1
  !! the polynomial to subtract from
  REAL( Real32 ), INTENT( IN ) :: obj2
  !! the number to subtract
  TYPE( Polynomial1D_ ) :: ans
  !! the difference
END FUNCTION func_Subtract_obj_Real32
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Subtracts a `Real64` number from a polynomial, returns a polynomial
!
! Use it as `obj1 - obj2`.
! It works like [[func_Subtract_obj_Int8]] with a `Real64` number.
!
! Returns:
!   ans : `Polynomial1D_` - the difference of `obj1` and `obj2`
!
! Examples
!
! - [test 1](|classes|Polynomial1D/examples/Subtract_test_1.F90)
!
! See also: [[func_Subtract_obj_Int8]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Subtract_obj_Real64( obj1, obj2 ) RESULT( Ans )
  CLASS( Polynomial1D_ ), INTENT( IN ) :: obj1
  !! the polynomial to subtract from
  REAL( Real64 ), INTENT( IN ) :: obj2
  !! the number to subtract
  TYPE( Polynomial1D_ ) :: ans
  !! the difference
END FUNCTION func_Subtract_obj_Real64
END INTERFACE

!----------------------------------------------------------------------------
!                                                       Subtract@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Subtracts a polynomial from an `Int8` number, returns a polynomial
!
! Use it as `obj1 - obj2`.
! The code converts the number `obj1` to a real.
! The result is `obj1` minus the polynomial `obj2`.
! It has the terms of `obj2` with their coefficients negated.
! If `obj2` has a term of degree 0, the result has `obj1` minus that
! coefficient as its constant term.
! Otherwise the result gets a new term of degree 0 with coefficient
! `obj1`.
!
! The functions `func_Subtract_Int16_obj`, `func_Subtract_Int32_obj`
! and `func_Subtract_Int64_obj` do the same for other integer kinds.
! `func_Subtract_Real32_obj` and `func_Subtract_Real64_obj` take reals.
!
! If `obj2` has no terms, the result is the constant `obj1`.
!
! Changes:
!   - 2026-12-16: The result negates every coefficient of `obj2`
!   - 2026-12-16: `obj2` can be an empty polynomial
!
! Returns:
!   ans : `Polynomial1D_` - the difference of `obj1` and `obj2`
!
! Examples
!
! - [test 3](|classes|Polynomial1D/examples/Subtract_test_3.F90)
! - [test 4](|classes|Polynomial1D/examples/Subtract_test_4.F90)

INTERFACE
MODULE ELEMENTAL FUNCTION func_Subtract_Int8_obj( obj1, obj2 ) RESULT( Ans )
  INTEGER( Int8 ), INTENT( IN ) :: obj1
  !! the number to subtract from
  CLASS( Polynomial1D_ ), INTENT( IN ) :: obj2
  !! the polynomial to subtract
  TYPE( Polynomial1D_ ) :: ans
  !! the difference
END FUNCTION func_Subtract_Int8_obj
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Subtracts a polynomial from an `Int16` number, returns a polynomial
!
! Use it as `obj1 - obj2`.
! It works like [[func_Subtract_Int8_obj]] with an `Int16` number.
!
! Returns:
!   ans : `Polynomial1D_` - the difference of `obj1` and `obj2`
!
! Examples
!
! - [test 3](|classes|Polynomial1D/examples/Subtract_test_3.F90)
!
! See also: [[func_Subtract_Int8_obj]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Subtract_Int16_obj( obj1, obj2 ) RESULT( Ans )
  INTEGER( Int16 ), INTENT( IN ) :: obj1
  !! the number to subtract from
  CLASS( Polynomial1D_ ), INTENT( IN ) :: obj2
  !! the polynomial to subtract
  TYPE( Polynomial1D_ ) :: ans
  !! the difference
END FUNCTION func_Subtract_Int16_obj
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Subtracts a polynomial from an `Int32` number, returns a polynomial
!
! Use it as `obj1 - obj2`.
! It works like [[func_Subtract_Int8_obj]] with an `Int32` number.
!
! Returns:
!   ans : `Polynomial1D_` - the difference of `obj1` and `obj2`
!
! Examples
!
! - [test 3](|classes|Polynomial1D/examples/Subtract_test_3.F90)
!
! See also: [[func_Subtract_Int8_obj]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Subtract_Int32_obj( obj1, obj2 ) RESULT( Ans )
  INTEGER( Int32 ), INTENT( IN ) :: obj1
  !! the number to subtract from
  CLASS( Polynomial1D_ ), INTENT( IN ) :: obj2
  !! the polynomial to subtract
  TYPE( Polynomial1D_ ) :: ans
  !! the difference
END FUNCTION func_Subtract_Int32_obj
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Subtracts a polynomial from an `Int64` number, returns a polynomial
!
! Use it as `obj1 - obj2`.
! It works like [[func_Subtract_Int8_obj]] with an `Int64` number.
!
! Returns:
!   ans : `Polynomial1D_` - the difference of `obj1` and `obj2`
!
! Examples
!
! - [test 3](|classes|Polynomial1D/examples/Subtract_test_3.F90)
!
! See also: [[func_Subtract_Int8_obj]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Subtract_Int64_obj( obj1, obj2 ) RESULT( Ans )
  INTEGER( Int64 ), INTENT( IN ) :: obj1
  !! the number to subtract from
  CLASS( Polynomial1D_ ), INTENT( IN ) :: obj2
  !! the polynomial to subtract
  TYPE( Polynomial1D_ ) :: ans
  !! the difference
END FUNCTION func_Subtract_Int64_obj
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Subtracts a polynomial from a `Real32` number, returns a polynomial
!
! Use it as `obj1 - obj2`.
! It works like [[func_Subtract_Int8_obj]] with a `Real32` number.
!
! Returns:
!   ans : `Polynomial1D_` - the difference of `obj1` and `obj2`
!
! Examples
!
! - [test 3](|classes|Polynomial1D/examples/Subtract_test_3.F90)
!
! See also: [[func_Subtract_Int8_obj]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Subtract_Real32_obj( obj1, obj2 ) RESULT( Ans )
  REAL( Real32 ), INTENT( IN ) :: obj1
  !! the number to subtract from
  CLASS( Polynomial1D_ ), INTENT( IN ) :: obj2
  !! the polynomial to subtract
  TYPE( Polynomial1D_ ) :: ans
  !! the difference
END FUNCTION func_Subtract_Real32_obj
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Subtracts a polynomial from a `Real64` number, returns a polynomial
!
! Use it as `obj1 - obj2`.
! It works like [[func_Subtract_Int8_obj]] with a `Real64` number.
!
! Returns:
!   ans : `Polynomial1D_` - the difference of `obj1` and `obj2`
!
! Examples
!
! - [test 3](|classes|Polynomial1D/examples/Subtract_test_3.F90)
!
! See also: [[func_Subtract_Int8_obj]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Subtract_Real64_obj( obj1, obj2 ) RESULT( Ans )
  REAL( Real64 ), INTENT( IN ) :: obj1
  !! the number to subtract from
  CLASS( Polynomial1D_ ), INTENT( IN ) :: obj2
  !! the polynomial to subtract
  TYPE( Polynomial1D_ ) :: ans
  !! the difference
END FUNCTION func_Subtract_Real64_obj
END INTERFACE
