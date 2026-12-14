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

INTERFACE OPERATOR( - )
  MODULE PROCEDURE func_Subtract_mono_mono,  &
    & func_Subtract_mono_Int8, &
    & func_Subtract_mono_Int16, &
    & func_Subtract_mono_Int32, &
    & func_Subtract_mono_Int64, &
    & func_Subtract_mono_Real32, &
    & func_Subtract_mono_Real64, &
    & func_Subtract_Int8_mono, &
    & func_Subtract_Int16_mono, &
    & func_Subtract_Int32_mono, &
    & func_Subtract_Int64_mono, &
    & func_Subtract_Real32_mono, &
    & func_Subtract_Real64_mono
END INTERFACE OPERATOR( - )

PUBLIC :: OPERATOR( - )

!----------------------------------------------------------------------------
!                                                   Subtract@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Subtracts two monomials, returns a polynomial
!
! Use it as `obj1 - obj2`.
! The result has two terms, both with the variable name of `obj1`.
! The term of degree `obj1%getDegree()` has coefficient 1.
! The term of degree `obj2%getDegree()` has coefficient -1.
!
! Returns:
!   ans : `Polynomial1D_` - the difference of `obj1` and `obj2`
!
! Examples
!
! - [test 1](|classes|Polynomial1D/examples/Subtract_test_1.F90)

INTERFACE
MODULE ELEMENTAL FUNCTION func_Subtract_mono_mono( obj1, obj2 ) RESULT( Ans )
  CLASS( Monomial1D_ ), INTENT( IN ) :: obj1
  !! the monomial to subtract from
  CLASS( Monomial1D_ ), INTENT( IN ) :: obj2
  !! the monomial to subtract
  TYPE( Polynomial1D_ ) :: ans
  !! the difference
END FUNCTION func_Subtract_mono_mono
END INTERFACE

!----------------------------------------------------------------------------
!                                                  Subtract@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Subtracts an `Int8` number from a monomial, returns a polynomial
!
! Use it as `obj1 - obj2`.
! The code converts the number `obj2` to a real.
! The result has two terms, with the variable name of `obj1`.
! The term of degree `obj1%getDegree()` has coefficient 1.
! The term of degree 0 has coefficient `-obj2`.
!
! The functions `func_Subtract_mono_Int16`, `func_Subtract_mono_Int32`
! and `func_Subtract_mono_Int64` do the same for other integer kinds.
! `func_Subtract_mono_Real32` and `func_Subtract_mono_Real64` take reals.
!
! Returns:
!   ans : `Polynomial1D_` - the difference of `obj1` and `obj2`
!
! Examples
!
! - [test 1](|classes|Polynomial1D/examples/Subtract_test_1.F90)

INTERFACE
MODULE ELEMENTAL FUNCTION func_Subtract_mono_Int8( obj1, obj2 ) RESULT( Ans )
  CLASS( Monomial1D_ ), INTENT( IN ) :: obj1
  !! the monomial
  INTEGER( Int8 ), INTENT( IN ) :: obj2
  !! the number to subtract
  TYPE( Polynomial1D_ ) :: ans
  !! the difference
END FUNCTION func_Subtract_mono_Int8
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Subtracts an `Int16` number from a monomial, returns a polynomial
!
! Use it as `obj1 - obj2`.
! It works like [[func_Subtract_mono_Int8]] with an `Int16` number.
!
! Returns:
!   ans : `Polynomial1D_` - the difference of `obj1` and `obj2`
!
! Examples
!
! - [test 1](|classes|Polynomial1D/examples/Subtract_test_1.F90)
!
! See also: [[func_Subtract_mono_Int8]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Subtract_mono_Int16( obj1, obj2 ) RESULT( Ans )
  CLASS( Monomial1D_ ), INTENT( IN ) :: obj1
  !! the monomial
  INTEGER( Int16 ), INTENT( IN ) :: obj2
  !! the number to subtract
  TYPE( Polynomial1D_ ) :: ans
  !! the difference
END FUNCTION func_Subtract_mono_Int16
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Subtracts an `Int32` number from a monomial, returns a polynomial
!
! Use it as `obj1 - obj2`.
! It works like [[func_Subtract_mono_Int8]] with an `Int32` number.
!
! Returns:
!   ans : `Polynomial1D_` - the difference of `obj1` and `obj2`
!
! Examples
!
! - [test 1](|classes|Polynomial1D/examples/Subtract_test_1.F90)
!
! See also: [[func_Subtract_mono_Int8]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Subtract_mono_Int32( obj1, obj2 ) RESULT( Ans )
  CLASS( Monomial1D_ ), INTENT( IN ) :: obj1
  !! the monomial
  INTEGER( Int32 ), INTENT( IN ) :: obj2
  !! the number to subtract
  TYPE( Polynomial1D_ ) :: ans
  !! the difference
END FUNCTION func_Subtract_mono_Int32
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Subtracts an `Int64` number from a monomial, returns a polynomial
!
! Use it as `obj1 - obj2`.
! It works like [[func_Subtract_mono_Int8]] with an `Int64` number.
!
! Returns:
!   ans : `Polynomial1D_` - the difference of `obj1` and `obj2`
!
! Examples
!
! - [test 1](|classes|Polynomial1D/examples/Subtract_test_1.F90)
!
! See also: [[func_Subtract_mono_Int8]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Subtract_mono_Int64( obj1, obj2 ) RESULT( Ans )
  CLASS( Monomial1D_ ), INTENT( IN ) :: obj1
  !! the monomial
  INTEGER( Int64 ), INTENT( IN ) :: obj2
  !! the number to subtract
  TYPE( Polynomial1D_ ) :: ans
  !! the difference
END FUNCTION func_Subtract_mono_Int64
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Subtracts a `Real32` number from a monomial, returns a polynomial
!
! Use it as `obj1 - obj2`.
! It works like [[func_Subtract_mono_Int8]] with a `Real32` number.
!
! Returns:
!   ans : `Polynomial1D_` - the difference of `obj1` and `obj2`
!
! Examples
!
! - [test 1](|classes|Polynomial1D/examples/Subtract_test_1.F90)
!
! See also: [[func_Subtract_mono_Int8]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Subtract_mono_Real32( obj1, obj2 ) RESULT( Ans )
  CLASS( Monomial1D_ ), INTENT( IN ) :: obj1
  !! the monomial
  REAL( Real32 ), INTENT( IN ) :: obj2
  !! the number to subtract
  TYPE( Polynomial1D_ ) :: ans
  !! the difference
END FUNCTION func_Subtract_mono_Real32
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Subtracts a `Real64` number from a monomial, returns a polynomial
!
! Use it as `obj1 - obj2`.
! It works like [[func_Subtract_mono_Int8]] with a `Real64` number.
!
! Returns:
!   ans : `Polynomial1D_` - the difference of `obj1` and `obj2`
!
! Examples
!
! - [test 1](|classes|Polynomial1D/examples/Subtract_test_1.F90)
!
! See also: [[func_Subtract_mono_Int8]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Subtract_mono_Real64( obj1, obj2 ) RESULT( Ans )
  CLASS( Monomial1D_ ), INTENT( IN ) :: obj1
  !! the monomial
  REAL( Real64 ), INTENT( IN ) :: obj2
  !! the number to subtract
  TYPE( Polynomial1D_ ) :: ans
  !! the difference
END FUNCTION func_Subtract_mono_Real64
END INTERFACE

!----------------------------------------------------------------------------
!                                                       Subtract@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Subtracts a monomial from an `Int8` number, returns a polynomial
!
! Use it as `obj1 - obj2`.
! The code converts the number `obj1` to a real.
! The result has two terms, with the variable name of `obj2`.
! The term of degree 0 has coefficient `obj1`.
! The term of degree `obj2%getDegree()` has coefficient -1.
!
! The functions `func_Subtract_Int16_mono`, `func_Subtract_Int32_mono`
! and `func_Subtract_Int64_mono` do the same for other integer kinds.
! `func_Subtract_Real32_mono` and `func_Subtract_Real64_mono` take reals.
!
! Returns:
!   ans : `Polynomial1D_` - the difference of `obj1` and `obj2`
!
! Examples
!
! - [test 1](|classes|Polynomial1D/examples/Subtract_test_1.F90)

INTERFACE
MODULE ELEMENTAL FUNCTION func_Subtract_Int8_mono( obj1, obj2 ) RESULT( Ans )
  INTEGER( Int8 ), INTENT( IN ) :: obj1
  !! the number to subtract from
  CLASS( Monomial1D_ ), INTENT( IN ) :: obj2
  !! the monomial to subtract
  TYPE( Polynomial1D_ ) :: ans
  !! the difference
END FUNCTION func_Subtract_Int8_mono
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Subtracts a monomial from an `Int16` number, returns a polynomial
!
! Use it as `obj1 - obj2`.
! It works like [[func_Subtract_Int8_mono]] with an `Int16` number.
!
! Returns:
!   ans : `Polynomial1D_` - the difference of `obj1` and `obj2`
!
! Examples
!
! - [test 1](|classes|Polynomial1D/examples/Subtract_test_1.F90)
!
! See also: [[func_Subtract_Int8_mono]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Subtract_Int16_mono( obj1, obj2 ) RESULT( Ans )
  INTEGER( Int16 ), INTENT( IN ) :: obj1
  !! the number to subtract from
  CLASS( Monomial1D_ ), INTENT( IN ) :: obj2
  !! the monomial to subtract
  TYPE( Polynomial1D_ ) :: ans
  !! the difference
END FUNCTION func_Subtract_Int16_mono
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Subtracts a monomial from an `Int32` number, returns a polynomial
!
! Use it as `obj1 - obj2`.
! It works like [[func_Subtract_Int8_mono]] with an `Int32` number.
!
! Returns:
!   ans : `Polynomial1D_` - the difference of `obj1` and `obj2`
!
! Examples
!
! - [test 1](|classes|Polynomial1D/examples/Subtract_test_1.F90)
!
! See also: [[func_Subtract_Int8_mono]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Subtract_Int32_mono( obj1, obj2 ) RESULT( Ans )
  INTEGER( Int32 ), INTENT( IN ) :: obj1
  !! the number to subtract from
  CLASS( Monomial1D_ ), INTENT( IN ) :: obj2
  !! the monomial to subtract
  TYPE( Polynomial1D_ ) :: ans
  !! the difference
END FUNCTION func_Subtract_Int32_mono
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Subtracts a monomial from an `Int64` number, returns a polynomial
!
! Use it as `obj1 - obj2`.
! It works like [[func_Subtract_Int8_mono]] with an `Int64` number.
!
! Returns:
!   ans : `Polynomial1D_` - the difference of `obj1` and `obj2`
!
! Examples
!
! - [test 1](|classes|Polynomial1D/examples/Subtract_test_1.F90)
!
! See also: [[func_Subtract_Int8_mono]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Subtract_Int64_mono( obj1, obj2 ) RESULT( Ans )
  INTEGER( Int64 ), INTENT( IN ) :: obj1
  !! the number to subtract from
  CLASS( Monomial1D_ ), INTENT( IN ) :: obj2
  !! the monomial to subtract
  TYPE( Polynomial1D_ ) :: ans
  !! the difference
END FUNCTION func_Subtract_Int64_mono
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Subtracts a monomial from a `Real32` number, returns a polynomial
!
! Use it as `obj1 - obj2`.
! It works like [[func_Subtract_Int8_mono]] with a `Real32` number.
!
! Returns:
!   ans : `Polynomial1D_` - the difference of `obj1` and `obj2`
!
! Examples
!
! - [test 1](|classes|Polynomial1D/examples/Subtract_test_1.F90)
!
! See also: [[func_Subtract_Int8_mono]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Subtract_Real32_mono( obj1, obj2 ) RESULT( Ans )
  REAL( Real32 ), INTENT( IN ) :: obj1
  !! the number to subtract from
  CLASS( Monomial1D_ ), INTENT( IN ) :: obj2
  !! the monomial to subtract
  TYPE( Polynomial1D_ ) :: ans
  !! the difference
END FUNCTION func_Subtract_Real32_mono
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Subtracts a monomial from a `Real64` number, returns a polynomial
!
! Use it as `obj1 - obj2`.
! It works like [[func_Subtract_Int8_mono]] with a `Real64` number.
!
! Returns:
!   ans : `Polynomial1D_` - the difference of `obj1` and `obj2`
!
! Examples
!
! - [test 1](|classes|Polynomial1D/examples/Subtract_test_1.F90)
!
! See also: [[func_Subtract_Int8_mono]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Subtract_Real64_mono( obj1, obj2 ) RESULT( Ans )
  REAL( Real64 ), INTENT( IN ) :: obj1
  !! the number to subtract from
  CLASS( Monomial1D_ ), INTENT( IN ) :: obj2
  !! the monomial to subtract
  TYPE( Polynomial1D_ ) :: ans
  !! the difference
END FUNCTION func_Subtract_Real64_mono
END INTERFACE
