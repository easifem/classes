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

INTERFACE OPERATOR(*)
  MODULE PROCEDURE func_Multiplication_mono_mono, &
    & func_Multiplication_mono_obj, &
    & func_Multiplication_mono_Int8, func_Multiplication_mono_Int16, &
    & func_Multiplication_mono_Int32, func_Multiplication_mono_Int64, &
    & func_Multiplication_mono_Real32, func_Multiplication_mono_Real64, &
    & func_Multiplication_Int8_mono, func_Multiplication_Int16_mono, &
    & func_Multiplication_Int32_mono, func_Multiplication_Int64_mono, &
    & func_Multiplication_Real32_mono, func_Multiplication_Real64_mono
END INTERFACE OPERATOR(*)

PUBLIC :: OPERATOR(*)

!----------------------------------------------------------------------------
!                                             Multiplication@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-12
! summary: Multiply two polynomials
!
! Returns the product `obj1 * obj2`. Every term of `obj1` is multiplied
! by every term of `obj2`. The result is built by `Initiate`, so
! products with equal powers are merged into one term. The variable
! names come from `obj1`.
!
! Examples
!
! - [test 1](|classes|Polynomial2D/examples/Multiplication_test_1.F90)
!
! See also: [[Polynomial2D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Multiplication_obj_obj( obj1, obj2 )&
  & RESULT( ans )
  CLASS( Polynomial2D_ ), INTENT( IN ) :: obj1
  !! the first factor
  CLASS( Polynomial2D_ ), INTENT( IN ) :: obj2
  !! the second factor
  TYPE( Polynomial2D_ ) :: ans
  !! the product `obj1 * obj2`
END FUNCTION func_Multiplication_obj_obj
END INTERFACE

!----------------------------------------------------------------------------
!                                             Multiplication@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-12
! summary: Multiply a polynomial by a monomial
!
! Returns the product `obj1 * obj2`. The monomial has coefficient 1.
! The result keeps the coefficients of `obj1`. It adds the degrees of
! `obj2` to the degrees of each term. The variable names come from
! `obj1`.
!
! Examples
!
! - [test 1](|classes|Polynomial2D/examples/Multiplication_test_1.F90)
!
! See also: [[Polynomial2D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Multiplication_obj_mono( obj1, obj2 ) &
  & RESULT( ans )
  CLASS( Polynomial2D_ ), INTENT( IN ) :: obj1
  !! the polynomial factor
  CLASS( Monomial2D_ ), INTENT( IN ) :: obj2
  !! the monomial factor
  TYPE( Polynomial2D_ ) :: ans
  !! the product `obj1 * obj2`
END FUNCTION func_Multiplication_obj_mono
END INTERFACE

!----------------------------------------------------------------------------
!                                             Multiplication@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-12
! summary: Multiply a monomial by a polynomial
!
! Returns the product `obj1 * obj2`. The monomial has coefficient 1.
! The result keeps the coefficients of `obj2`. It adds the degrees of
! `obj1` to the degrees of each term. The variable names come from
! `obj1`.
!
! Examples
!
! - [test 1](|classes|Polynomial2D/examples/Multiplication_test_1.F90)
!
! See also: [[Polynomial2D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Multiplication_mono_obj( obj1, obj2 ) &
  & RESULT( ans )
  CLASS( Monomial2D_ ), INTENT( IN ) :: obj1
  !! the monomial factor
  CLASS( Polynomial2D_ ), INTENT( IN ) :: obj2
  !! the polynomial factor
  TYPE( Polynomial2D_ ) :: ans
  !! the product `obj1 * obj2`
END FUNCTION func_Multiplication_mono_obj
END INTERFACE

!----------------------------------------------------------------------------
!                                             Multiplication@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-12
! summary: Multiply two monomials
!
! Returns the product `obj1 * obj2`. The result has one term with
! coefficient 1. Its degrees are the sums of the degrees of `obj1` and
! `obj2`. The variable names come from `obj1`.
!
! Examples
!
! - [test 1](|classes|Polynomial2D/examples/Multiplication_test_1.F90)
!
! See also: [[Polynomial2D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Multiplication_mono_mono( obj1, obj2 ) &
  & RESULT( ans )
  CLASS( Monomial2D_ ), INTENT( IN ) :: obj1
  !! the first monomial
  CLASS( Monomial2D_ ), INTENT( IN ) :: obj2
  !! the second monomial
  TYPE( Polynomial2D_ ) :: ans
  !! the product `obj1 * obj2`
END FUNCTION func_Multiplication_mono_mono
END INTERFACE

!----------------------------------------------------------------------------
!                                             Multiplication@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-12
! summary: Multiply a monomial by an `Int8` integer
!
! Returns the product `obj1 * obj2`. The result has one term. Its
! coefficient is `obj2`, and its degrees are those of `obj1`. The
! variable names come from `obj1`.
!
! Examples
!
! - [test 1](|classes|Polynomial2D/examples/Multiplication_test_1.F90)
!
! See also: [[Polynomial2D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Multiplication_mono_Int8( obj1, obj2 ) &
  & RESULT( ans )
  CLASS( Monomial2D_ ), INTENT( IN ) :: obj1
  !! the monomial factor
  INTEGER( Int8 ), INTENT( IN ) :: obj2
  !! the constant factor
  TYPE( Polynomial2D_ ) :: ans
  !! the product `obj1 * obj2`
END FUNCTION func_Multiplication_mono_Int8
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-12
! summary: Multiply a monomial by an `Int16` integer
!
! Returns the product `obj1 * obj2`. The result has one term. Its
! coefficient is `obj2`, and its degrees are those of `obj1`. The
! variable names come from `obj1`.
!
! Examples
!
! - [test 1](|classes|Polynomial2D/examples/Multiplication_test_1.F90)
!
! See also: [[Polynomial2D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Multiplication_mono_Int16( obj1, obj2 )  &
  & RESULT( ans )
  CLASS( Monomial2D_ ), INTENT( IN ) :: obj1
  !! the monomial factor
  INTEGER( Int16 ), INTENT( IN ) :: obj2
  !! the constant factor
  TYPE( Polynomial2D_ ) :: ans
  !! the product `obj1 * obj2`
END FUNCTION func_Multiplication_mono_Int16
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-12
! summary: Multiply a monomial by an `Int32` integer
!
! Returns the product `obj1 * obj2`. The result has one term. Its
! coefficient is `obj2`, and its degrees are those of `obj1`. The
! variable names come from `obj1`.
!
! Examples
!
! - [test 1](|classes|Polynomial2D/examples/Multiplication_test_1.F90)
!
! See also: [[Polynomial2D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Multiplication_mono_Int32( obj1, obj2 ) &
  & RESULT( ans )
  CLASS( Monomial2D_ ), INTENT( IN ) :: obj1
  !! the monomial factor
  INTEGER( Int32 ), INTENT( IN ) :: obj2
  !! the constant factor
  TYPE( Polynomial2D_ ) :: ans
  !! the product `obj1 * obj2`
END FUNCTION func_Multiplication_mono_Int32
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-12
! summary: Multiply a monomial by an `Int64` integer
!
! Returns the product `obj1 * obj2`. The result has one term. Its
! coefficient is `obj2`, and its degrees are those of `obj1`. The
! variable names come from `obj1`.
!
! Examples
!
! - [test 1](|classes|Polynomial2D/examples/Multiplication_test_1.F90)
!
! See also: [[Polynomial2D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Multiplication_mono_Int64( obj1, obj2 ) &
  & RESULT( ans )
  CLASS( Monomial2D_ ), INTENT( IN ) :: obj1
  !! the monomial factor
  INTEGER( Int64 ), INTENT( IN ) :: obj2
  !! the constant factor
  TYPE( Polynomial2D_ ) :: ans
  !! the product `obj1 * obj2`
END FUNCTION func_Multiplication_mono_Int64
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-12
! summary: Multiply a monomial by a `Real32` number
!
! Returns the product `obj1 * obj2`. The result has one term. Its
! coefficient is `obj2`, and its degrees are those of `obj1`. The
! variable names come from `obj1`.
!
! Examples
!
! - [test 1](|classes|Polynomial2D/examples/Multiplication_test_1.F90)
!
! See also: [[Polynomial2D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Multiplication_mono_Real32( obj1, obj2 ) &
  & RESULT( ans )
  CLASS( Monomial2D_ ), INTENT( IN ) :: obj1
  !! the monomial factor
  REAL( Real32 ), INTENT( IN ) :: obj2
  !! the constant factor
  TYPE( Polynomial2D_ ) :: ans
  !! the product `obj1 * obj2`
END FUNCTION func_Multiplication_mono_Real32
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-12
! summary: Multiply a monomial by a `Real64` number
!
! Returns the product `obj1 * obj2`. The result has one term. Its
! coefficient is `obj2`, and its degrees are those of `obj1`. The
! variable names come from `obj1`.
!
! Examples
!
! - [test 1](|classes|Polynomial2D/examples/Multiplication_test_1.F90)
!
! See also: [[Polynomial2D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Multiplication_mono_Real64( obj1, obj2 ) &
  & RESULT( ans )
  CLASS( Monomial2D_ ), INTENT( IN ) :: obj1
  !! the monomial factor
  REAL( Real64 ), INTENT( IN ) :: obj2
  !! the constant factor
  TYPE( Polynomial2D_ ) :: ans
  !! the product `obj1 * obj2`
END FUNCTION func_Multiplication_mono_Real64
END INTERFACE

!----------------------------------------------------------------------------
!                                             Multiplication@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Multiply an `Int8` integer by a monomial
!
! Returns the product `obj1 * obj2`. The result has one term. Its
! coefficient is `obj1`, and its degrees are those of `obj2`. The
! variable names come from `obj2`.
!
! Examples
!
! - [test 1](|classes|Polynomial2D/examples/Multiplication_test_1.F90)
!
! See also: [[Polynomial2D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Multiplication_Int8_mono( obj1, obj2 ) &
  & RESULT( ans )
  INTEGER( Int8 ), INTENT( IN ) :: obj1
  !! the constant factor
  CLASS( Monomial2D_ ), INTENT( IN ) :: obj2
  !! the monomial factor
  TYPE( Polynomial2D_ ) :: ans
  !! the product `obj1 * obj2`
END FUNCTION func_Multiplication_Int8_mono
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------


!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Multiply an `Int16` integer by a monomial
!
! Returns the product `obj1 * obj2`. The result has one term. Its
! coefficient is `obj1`, and its degrees are those of `obj2`. The
! variable names come from `obj2`.
!
! Examples
!
! - [test 1](|classes|Polynomial2D/examples/Multiplication_test_1.F90)
!
! See also: [[Polynomial2D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Multiplication_Int16_mono( obj1, obj2 ) &
  & RESULT( ans )
  INTEGER( Int16 ), INTENT( IN ) :: obj1
  !! the constant factor
  CLASS( Monomial2D_ ), INTENT( IN ) :: obj2
  !! the monomial factor
  TYPE( Polynomial2D_ ) :: ans
  !! the product `obj1 * obj2`
END FUNCTION func_Multiplication_Int16_mono
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------


!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Multiply an `Int32` integer by a monomial
!
! Returns the product `obj1 * obj2`. The result has one term. Its
! coefficient is `obj1`, and its degrees are those of `obj2`. The
! variable names come from `obj2`.
!
! Examples
!
! - [test 1](|classes|Polynomial2D/examples/Multiplication_test_1.F90)
!
! See also: [[Polynomial2D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Multiplication_Int32_mono( obj1, obj2 ) &
  & RESULT( ans )
  INTEGER( Int32 ), INTENT( IN ) :: obj1
  !! the constant factor
  CLASS( Monomial2D_ ), INTENT( IN ) :: obj2
  !! the monomial factor
  TYPE( Polynomial2D_ ) :: ans
  !! the product `obj1 * obj2`
END FUNCTION func_Multiplication_Int32_mono
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------


!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Multiply an `Int64` integer by a monomial
!
! Returns the product `obj1 * obj2`. The result has one term. Its
! coefficient is `obj1`, and its degrees are those of `obj2`. The
! variable names come from `obj2`.
!
! Examples
!
! - [test 1](|classes|Polynomial2D/examples/Multiplication_test_1.F90)
!
! See also: [[Polynomial2D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Multiplication_Int64_mono( obj1, obj2 ) &
  & RESULT( ans )
  INTEGER( Int64 ), INTENT( IN ) :: obj1
  !! the constant factor
  CLASS( Monomial2D_ ), INTENT( IN ) :: obj2
  !! the monomial factor
  TYPE( Polynomial2D_ ) :: ans
  !! the product `obj1 * obj2`
END FUNCTION func_Multiplication_Int64_mono
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------


!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Multiply a `Real32` number by a monomial
!
! Returns the product `obj1 * obj2`. The result has one term. Its
! coefficient is `obj1`, and its degrees are those of `obj2`. The
! variable names come from `obj2`.
!
! Examples
!
! - [test 1](|classes|Polynomial2D/examples/Multiplication_test_1.F90)
!
! See also: [[Polynomial2D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Multiplication_Real32_mono( obj1, obj2 ) &
  & RESULT( ans )
  REAL( Real32 ), INTENT( IN ) :: obj1
  !! the constant factor
  CLASS( Monomial2D_ ), INTENT( IN ) :: obj2
  !! the monomial factor
  TYPE( Polynomial2D_ ) :: ans
  !! the product `obj1 * obj2`
END FUNCTION func_Multiplication_Real32_mono
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Multiply a `Real64` number by a monomial
!
! Returns the product `obj1 * obj2`. The result has one term. Its
! coefficient is `obj1`, and its degrees are those of `obj2`. The
! variable names come from `obj2`.
!
! Examples
!
! - [test 1](|classes|Polynomial2D/examples/Multiplication_test_1.F90)
!
! See also: [[Polynomial2D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Multiplication_Real64_mono( obj1, obj2 ) &
  & RESULT( ans )
  REAL( Real64 ), INTENT( IN ) :: obj1
  !! the constant factor
  CLASS( Monomial2D_ ), INTENT( IN ) :: obj2
  !! the monomial factor
  TYPE( Polynomial2D_ ) :: ans
  !! the product `obj1 * obj2`
END FUNCTION func_Multiplication_Real64_mono
END INTERFACE

!----------------------------------------------------------------------------
!                                             Multiplication@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Multiply a polynomial by an `Int8` integer
!
! Returns the product `obj1 * obj2`. Every coefficient of `obj1` is
! multiplied by `obj2`. The degrees and the variable names stay the
! same.
!
! Examples
!
! - [test 1](|classes|Polynomial2D/examples/Multiplication_test_1.F90)
!
! See also: [[Polynomial2D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Multiplication_obj_Int8( obj1, obj2 ) &
  & RESULT( Ans )
  CLASS( Polynomial2D_ ), INTENT( IN ) :: obj1
  !! the polynomial factor
  INTEGER( Int8 ), INTENT( IN ) :: obj2
  !! the constant factor
  TYPE( Polynomial2D_ ) :: ans
  !! the product `obj1 * obj2`
END FUNCTION func_Multiplication_obj_Int8
END INTERFACE

!----------------------------------------------------------------------------
!                                              Multiplication@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Multiply a polynomial by an `Int16` integer
!
! Returns the product `obj1 * obj2`. Every coefficient of `obj1` is
! multiplied by `obj2`. The degrees and the variable names stay the
! same.
!
! Examples
!
! - [test 1](|classes|Polynomial2D/examples/Multiplication_test_1.F90)
!
! See also: [[Polynomial2D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Multiplication_obj_Int16( obj1, obj2 ) &
  & RESULT( Ans )
  CLASS( Polynomial2D_ ), INTENT( IN ) :: obj1
  !! the polynomial factor
  INTEGER( Int16 ), INTENT( IN ) :: obj2
  !! the constant factor
  TYPE( Polynomial2D_ ) :: ans
  !! the product `obj1 * obj2`
END FUNCTION func_Multiplication_obj_Int16
END INTERFACE

!----------------------------------------------------------------------------
!                                             Multiplication@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Multiply a polynomial by an `Int32` integer
!
! Returns the product `obj1 * obj2`. Every coefficient of `obj1` is
! multiplied by `obj2`. The degrees and the variable names stay the
! same.
!
! Examples
!
! - [test 1](|classes|Polynomial2D/examples/Multiplication_test_1.F90)
!
! See also: [[Polynomial2D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Multiplication_obj_Int32( obj1, obj2 ) &
  & RESULT( Ans )
  CLASS( Polynomial2D_ ), INTENT( IN ) :: obj1
  !! the polynomial factor
  INTEGER( Int32 ), INTENT( IN ) :: obj2
  !! the constant factor
  TYPE( Polynomial2D_ ) :: ans
  !! the product `obj1 * obj2`
END FUNCTION func_Multiplication_obj_Int32
END INTERFACE

!----------------------------------------------------------------------------
!                                             Multiplication@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Multiply a polynomial by an `Int64` integer
!
! Returns the product `obj1 * obj2`. Every coefficient of `obj1` is
! multiplied by `obj2`. The degrees and the variable names stay the
! same.
!
! Examples
!
! - [test 1](|classes|Polynomial2D/examples/Multiplication_test_1.F90)
!
! See also: [[Polynomial2D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Multiplication_obj_Int64( obj1, obj2 ) &
  & RESULT( Ans )
  CLASS( Polynomial2D_ ), INTENT( IN ) :: obj1
  !! the polynomial factor
  INTEGER( Int64 ), INTENT( IN ) :: obj2
  !! the constant factor
  TYPE( Polynomial2D_ ) :: ans
  !! the product `obj1 * obj2`
END FUNCTION func_Multiplication_obj_Int64
END INTERFACE

!----------------------------------------------------------------------------
!                                             Multiplication@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Multiply a polynomial by a `Real32` number
!
! Returns the product `obj1 * obj2`. Every coefficient of `obj1` is
! multiplied by `obj2`. The degrees and the variable names stay the
! same.
!
! Examples
!
! - [test 1](|classes|Polynomial2D/examples/Multiplication_test_1.F90)
!
! See also: [[Polynomial2D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Multiplication_obj_Real32( obj1, obj2 ) &
  & RESULT( Ans )
  CLASS( Polynomial2D_ ), INTENT( IN ) :: obj1
  !! the polynomial factor
  REAL( Real32 ), INTENT( IN ) :: obj2
  !! the constant factor
  TYPE( Polynomial2D_ ) :: ans
  !! the product `obj1 * obj2`
END FUNCTION func_Multiplication_obj_Real32
END INTERFACE

!----------------------------------------------------------------------------
!                                             Multiplication@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Multiply a polynomial by a `Real64` number
!
! Returns the product `obj1 * obj2`. Every coefficient of `obj1` is
! multiplied by `obj2`. The degrees and the variable names stay the
! same.
!
! Examples
!
! - [test 1](|classes|Polynomial2D/examples/Multiplication_test_1.F90)
!
! See also: [[Polynomial2D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Multiplication_obj_Real64( obj1, obj2 ) &
  & RESULT( Ans )
  CLASS( Polynomial2D_ ), INTENT( IN ) :: obj1
  !! the polynomial factor
  REAL( Real64 ), INTENT( IN ) :: obj2
  !! the constant factor
  TYPE( Polynomial2D_ ) :: ans
  !! the product `obj1 * obj2`
END FUNCTION func_Multiplication_obj_Real64
END INTERFACE

!----------------------------------------------------------------------------
!                                             Multiplication@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Multiply an `Int8` integer by a polynomial
!
! Returns the product `obj1 * obj2`. Every coefficient of `obj2` is
! multiplied by `obj1`. The degrees and the variable names stay the
! same.
!
! Examples
!
! - [test 1](|classes|Polynomial2D/examples/Multiplication_test_1.F90)
!
! See also: [[Polynomial2D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Multiplication_Int8_obj( obj1, obj2 ) &
  & RESULT( Ans )
  INTEGER( Int8 ), INTENT( IN ) :: obj1
  !! the constant factor
  CLASS( Polynomial2D_ ), INTENT( IN ) :: obj2
  !! the polynomial factor
  TYPE( Polynomial2D_ ) :: ans
  !! the product `obj1 * obj2`
END FUNCTION func_Multiplication_Int8_obj
END INTERFACE

!----------------------------------------------------------------------------
!                                             Multiplication@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Multiply an `Int16` integer by a polynomial
!
! Returns the product `obj1 * obj2`. Every coefficient of `obj2` is
! multiplied by `obj1`. The degrees and the variable names stay the
! same.
!
! Examples
!
! - [test 1](|classes|Polynomial2D/examples/Multiplication_test_1.F90)
!
! See also: [[Polynomial2D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Multiplication_Int16_obj( obj1, obj2 ) &
  & RESULT( Ans )
  INTEGER( Int16 ), INTENT( IN ) :: obj1
  !! the constant factor
  CLASS( Polynomial2D_ ), INTENT( IN ) :: obj2
  !! the polynomial factor
  TYPE( Polynomial2D_ ) :: ans
  !! the product `obj1 * obj2`
END FUNCTION func_Multiplication_Int16_obj
END INTERFACE

!----------------------------------------------------------------------------
!                                             Multiplication@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Multiply an `Int32` integer by a polynomial
!
! Returns the product `obj1 * obj2`. Every coefficient of `obj2` is
! multiplied by `obj1`. The degrees and the variable names stay the
! same.
!
! Examples
!
! - [test 1](|classes|Polynomial2D/examples/Multiplication_test_1.F90)
!
! See also: [[Polynomial2D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Multiplication_Int32_obj( obj1, obj2 ) &
  & RESULT( Ans )
  INTEGER( Int32 ), INTENT( IN ) :: obj1
  !! the constant factor
  CLASS( Polynomial2D_ ), INTENT( IN ) :: obj2
  !! the polynomial factor
  TYPE( Polynomial2D_ ) :: ans
  !! the product `obj1 * obj2`
END FUNCTION func_Multiplication_Int32_obj
END INTERFACE

!----------------------------------------------------------------------------
!                                             Multiplication@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Multiply an `Int64` integer by a polynomial
!
! Returns the product `obj1 * obj2`. Every coefficient of `obj2` is
! multiplied by `obj1`. The degrees and the variable names stay the
! same.
!
! Examples
!
! - [test 1](|classes|Polynomial2D/examples/Multiplication_test_1.F90)
!
! See also: [[Polynomial2D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Multiplication_Int64_obj( obj1, obj2 ) &
  & RESULT( Ans )
  INTEGER( Int64 ), INTENT( IN ) :: obj1
  !! the constant factor
  CLASS( Polynomial2D_ ), INTENT( IN ) :: obj2
  !! the polynomial factor
  TYPE( Polynomial2D_ ) :: ans
  !! the product `obj1 * obj2`
END FUNCTION func_Multiplication_Int64_obj
END INTERFACE

!----------------------------------------------------------------------------
!                                             Multiplication@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Multiply a `Real32` number by a polynomial
!
! Returns the product `obj1 * obj2`. Every coefficient of `obj2` is
! multiplied by `obj1`. The degrees and the variable names stay the
! same.
!
! Examples
!
! - [test 1](|classes|Polynomial2D/examples/Multiplication_test_1.F90)
!
! See also: [[Polynomial2D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Multiplication_Real32_obj( obj1, obj2 ) &
  & RESULT( Ans )
  REAL( Real32 ), INTENT( IN ) :: obj1
  !! the constant factor
  CLASS( Polynomial2D_ ), INTENT( IN ) :: obj2
  !! the polynomial factor
  TYPE( Polynomial2D_ ) :: ans
  !! the product `obj1 * obj2`
END FUNCTION func_Multiplication_Real32_obj
END INTERFACE

!----------------------------------------------------------------------------
!                                             Multiplication@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Multiply a `Real64` number by a polynomial
!
! Returns the product `obj1 * obj2`. Every coefficient of `obj2` is
! multiplied by `obj1`. The degrees and the variable names stay the
! same.
!
! Examples
!
! - [test 1](|classes|Polynomial2D/examples/Multiplication_test_1.F90)
!
! See also: [[Polynomial2D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Multiplication_Real64_obj( obj1, obj2 ) &
  & RESULT( Ans )
  REAL( Real64 ), INTENT( IN ) :: obj1
  !! the constant factor
  CLASS( Polynomial2D_ ), INTENT( IN ) :: obj2
  !! the polynomial factor
  TYPE( Polynomial2D_ ) :: ans
  !! the product `obj1 * obj2`
END FUNCTION func_Multiplication_Real64_obj
END INTERFACE
