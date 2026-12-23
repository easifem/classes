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

INTERFACE OPERATOR(-)
  MODULE PROCEDURE func_Subtract_mono_mono, func_Subtract_mono_obj, &
    & func_Subtract_mono_Int8, func_Subtract_mono_Int16, &
    & func_Subtract_mono_Int32, func_Subtract_mono_Int64, &
    & func_Subtract_mono_Real32, func_Subtract_mono_Real64, &
    & func_Subtract_Int8_mono, func_Subtract_Int16_mono, &
    & func_Subtract_Int32_mono, func_Subtract_Int64_mono, &
    & func_Subtract_Real32_mono, func_Subtract_Real64_mono
END INTERFACE OPERATOR(-)

PUBLIC :: OPERATOR(-)

!----------------------------------------------------------------------------
!                                                   Subtract@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-12
! summary: Subtract two polynomials
!
! Returns the polynomial `obj1` minus the polynomial `obj2`. The result
! holds the terms of `obj1`, followed by the terms of `obj2` with
! negated coefficients. The variable names come from `obj1`.
!
! Examples
!
! - [test 1](|classes|Polynomial2D/examples/Subtract_test_1.F90)
!
! See also: [[Polynomial2D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Subtract_obj_obj( obj1, obj2 ) RESULT( ans )
  CLASS( Polynomial2D_ ), INTENT( IN ) :: obj1
  !! the polynomial to subtract from
  CLASS( Polynomial2D_ ), INTENT( IN ) :: obj2
  !! the polynomial to subtract
  TYPE( Polynomial2D_ ) :: ans
  !! the difference `obj1 - obj2`
END FUNCTION func_Subtract_obj_obj
END INTERFACE

!----------------------------------------------------------------------------
!                                                   Subtract@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-12
! summary: Subtract a monomial from a polynomial
!
! Returns the polynomial `obj1` minus the monomial `obj2`. The monomial
! has coefficient 1. The result holds the terms of `obj1`, followed by
! the monomial with coefficient -1. The variable names come from `obj1`.
!
! Examples
!
! - [test 1](|classes|Polynomial2D/examples/Subtract_test_1.F90)
!
! See also: [[Polynomial2D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Subtract_obj_mono( obj1, obj2 ) RESULT( ans )
  CLASS( Polynomial2D_ ), INTENT( IN ) :: obj1
  !! the polynomial to subtract from
  CLASS( Monomial2D_ ), INTENT( IN ) :: obj2
  !! the monomial to subtract
  TYPE( Polynomial2D_ ) :: ans
  !! the difference `obj1 - obj2`
END FUNCTION func_Subtract_obj_mono
END INTERFACE

!----------------------------------------------------------------------------
!                                                   Subtract@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-12
! summary: Subtract a polynomial from a monomial
!
! Returns the monomial `obj1` minus the polynomial `obj2`. The monomial
! has coefficient 1. The result holds the terms of `obj2` with negated
! coefficients, followed by the monomial. The variable names come from
! `obj1`.
!
! Examples
!
! - [test 1](|classes|Polynomial2D/examples/Subtract_test_1.F90)
!
! See also: [[Polynomial2D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Subtract_mono_obj( obj1, obj2 ) RESULT( ans )
  CLASS( Monomial2D_ ), INTENT( IN ) :: obj1
  !! the monomial to subtract from
  CLASS( Polynomial2D_ ), INTENT( IN ) :: obj2
  !! the polynomial to subtract
  TYPE( Polynomial2D_ ) :: ans
  !! the difference `obj1 - obj2`
END FUNCTION func_Subtract_mono_obj
END INTERFACE

!----------------------------------------------------------------------------
!                                                   Subtract@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-12
! summary: Subtract two monomials to get a polynomial
!
! Returns the monomial `obj1` minus the monomial `obj2`. Both monomials
! have coefficient 1. The result has two terms, with coefficients 1 and
! -1. The variable names come from `obj1`.
!
! Examples
!
! - [test 1](|classes|Polynomial2D/examples/Subtract_test_1.F90)
!
! See also: [[Polynomial2D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Subtract_mono_mono( obj1, obj2 ) RESULT( ans )
  CLASS( Monomial2D_ ), INTENT( IN ) :: obj1
  !! the monomial to subtract from
  CLASS( Monomial2D_ ), INTENT( IN ) :: obj2
  !! the monomial to subtract
  TYPE( Polynomial2D_ ) :: ans
  !! the difference `obj1 - obj2`
END FUNCTION func_Subtract_mono_mono
END INTERFACE

!----------------------------------------------------------------------------
!                                                   Subtract@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-12
! summary: Subtract an `Int8` integer from a monomial
!
! Returns the monomial `obj1` minus the constant `obj2`. The monomial
! has coefficient 1. The result has two terms: the constant `-obj2` and
! the monomial. The variable names come from `obj1`.
!
! Examples
!
! - [test 1](|classes|Polynomial2D/examples/Subtract_test_1.F90)
!
! See also: [[Polynomial2D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Subtract_mono_Int8( obj1, obj2 ) RESULT( ans )
  CLASS( Monomial2D_ ), INTENT( IN ) :: obj1
  !! the monomial to subtract from
  INTEGER( Int8 ), INTENT( IN ) :: obj2
  !! the constant to subtract
  TYPE( Polynomial2D_ ) :: ans
  !! the difference `obj1 - obj2`
END FUNCTION func_Subtract_mono_Int8
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-12
! summary: Subtract an `Int16` integer from a monomial
!
! Returns the monomial `obj1` minus the constant `obj2`. The monomial
! has coefficient 1. The result has two terms: the constant `-obj2` and
! the monomial. The variable names come from `obj1`.
!
! Examples
!
! - [test 1](|classes|Polynomial2D/examples/Subtract_test_1.F90)
!
! See also: [[Polynomial2D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Subtract_mono_Int16( obj1, obj2 ) RESULT( ans )
  CLASS( Monomial2D_ ), INTENT( IN ) :: obj1
  !! the monomial to subtract from
  INTEGER( Int16 ), INTENT( IN ) :: obj2
  !! the constant to subtract
  TYPE( Polynomial2D_ ) :: ans
  !! the difference `obj1 - obj2`
END FUNCTION func_Subtract_mono_Int16
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-12
! summary: Subtract an `Int32` integer from a monomial
!
! Returns the monomial `obj1` minus the constant `obj2`. The monomial
! has coefficient 1. The result has two terms: the constant `-obj2` and
! the monomial. The variable names come from `obj1`.
!
! Examples
!
! - [test 1](|classes|Polynomial2D/examples/Subtract_test_1.F90)
!
! See also: [[Polynomial2D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Subtract_mono_Int32( obj1, obj2 ) RESULT( ans )
  CLASS( Monomial2D_ ), INTENT( IN ) :: obj1
  !! the monomial to subtract from
  INTEGER( Int32 ), INTENT( IN ) :: obj2
  !! the constant to subtract
  TYPE( Polynomial2D_ ) :: ans
  !! the difference `obj1 - obj2`
END FUNCTION func_Subtract_mono_Int32
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-12
! summary: Subtract an `Int64` integer from a monomial
!
! Returns the monomial `obj1` minus the constant `obj2`. The monomial
! has coefficient 1. The result has two terms: the constant `-obj2` and
! the monomial. The variable names come from `obj1`.
!
! Examples
!
! - [test 1](|classes|Polynomial2D/examples/Subtract_test_1.F90)
!
! See also: [[Polynomial2D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Subtract_mono_Int64( obj1, obj2 ) RESULT( ans )
  CLASS( Monomial2D_ ), INTENT( IN ) :: obj1
  !! the monomial to subtract from
  INTEGER( Int64 ), INTENT( IN ) :: obj2
  !! the constant to subtract
  TYPE( Polynomial2D_ ) :: ans
  !! the difference `obj1 - obj2`
END FUNCTION func_Subtract_mono_Int64
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-12
! summary: Subtract a `Real32` number from a monomial
!
! Returns the monomial `obj1` minus the constant `obj2`. The monomial
! has coefficient 1. The result has two terms: the constant `-obj2` and
! the monomial. The variable names come from `obj1`.
!
! Examples
!
! - [test 1](|classes|Polynomial2D/examples/Subtract_test_1.F90)
!
! See also: [[Polynomial2D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Subtract_mono_Real32( obj1, obj2 ) &
  & RESULT( ans )
  CLASS( Monomial2D_ ), INTENT( IN ) :: obj1
  !! the monomial to subtract from
  REAL( Real32 ), INTENT( IN ) :: obj2
  !! the constant to subtract
  TYPE( Polynomial2D_ ) :: ans
  !! the difference `obj1 - obj2`
END FUNCTION func_Subtract_mono_Real32
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-12
! summary: Subtract a `Real64` number from a monomial
!
! Returns the monomial `obj1` minus the constant `obj2`. The monomial
! has coefficient 1. The result has two terms: the constant `-obj2` and
! the monomial. The variable names come from `obj1`.
!
! Examples
!
! - [test 1](|classes|Polynomial2D/examples/Subtract_test_1.F90)
!
! See also: [[Polynomial2D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Subtract_mono_Real64( obj1, obj2 ) &
  & RESULT( ans )
  CLASS( Monomial2D_ ), INTENT( IN ) :: obj1
  !! the monomial to subtract from
  REAL( Real64 ), INTENT( IN ) :: obj2
  !! the constant to subtract
  TYPE( Polynomial2D_ ) :: ans
  !! the difference `obj1 - obj2`
END FUNCTION func_Subtract_mono_Real64
END INTERFACE

!----------------------------------------------------------------------------
!                                                  Subtract@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Subtract a monomial from an `Int8` integer
!
! Returns the constant `obj1` minus the monomial `obj2`. The monomial
! has coefficient 1. The result has two terms: the constant `obj1` and
! the monomial with coefficient -1. The variable names come from `obj2`.
!
! Examples
!
! - [test 1](|classes|Polynomial2D/examples/Subtract_test_1.F90)
!
! See also: [[Polynomial2D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Subtract_Int8_mono( obj1, obj2 ) RESULT( ans )
  INTEGER( Int8 ), INTENT( IN ) :: obj1
  !! the constant to subtract from
  CLASS( Monomial2D_ ), INTENT( IN ) :: obj2
  !! the monomial to subtract
  TYPE( Polynomial2D_ ) :: ans
  !! the difference `obj1 - obj2`
END FUNCTION func_Subtract_Int8_mono
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Subtract a monomial from an `Int16` integer
!
! Returns the constant `obj1` minus the monomial `obj2`. The monomial
! has coefficient 1. The result has two terms: the constant `obj1` and
! the monomial with coefficient -1. The variable names come from `obj2`.
!
! Examples
!
! - [test 1](|classes|Polynomial2D/examples/Subtract_test_1.F90)
!
! See also: [[Polynomial2D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Subtract_Int16_mono( obj1, obj2 ) RESULT( ans )
  INTEGER( Int16 ), INTENT( IN ) :: obj1
  !! the constant to subtract from
  CLASS( Monomial2D_ ), INTENT( IN ) :: obj2
  !! the monomial to subtract
  TYPE( Polynomial2D_ ) :: ans
  !! the difference `obj1 - obj2`
END FUNCTION func_Subtract_Int16_mono
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Subtract a monomial from an `Int32` integer
!
! Returns the constant `obj1` minus the monomial `obj2`. The monomial
! has coefficient 1. The result has two terms: the constant `obj1` and
! the monomial with coefficient -1. The variable names come from `obj2`.
!
! Examples
!
! - [test 1](|classes|Polynomial2D/examples/Subtract_test_1.F90)
!
! See also: [[Polynomial2D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Subtract_Int32_mono( obj1, obj2 ) RESULT( ans )
  INTEGER( Int32 ), INTENT( IN ) :: obj1
  !! the constant to subtract from
  CLASS( Monomial2D_ ), INTENT( IN ) :: obj2
  !! the monomial to subtract
  TYPE( Polynomial2D_ ) :: ans
  !! the difference `obj1 - obj2`
END FUNCTION func_Subtract_Int32_mono
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Subtract a monomial from an `Int64` integer
!
! Returns the constant `obj1` minus the monomial `obj2`. The monomial
! has coefficient 1. The result has two terms: the constant `obj1` and
! the monomial with coefficient -1. The variable names come from `obj2`.
!
! Examples
!
! - [test 1](|classes|Polynomial2D/examples/Subtract_test_1.F90)
!
! See also: [[Polynomial2D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Subtract_Int64_mono( obj1, obj2 ) RESULT( ans )
  INTEGER( Int64 ), INTENT( IN ) :: obj1
  !! the constant to subtract from
  CLASS( Monomial2D_ ), INTENT( IN ) :: obj2
  !! the monomial to subtract
  TYPE( Polynomial2D_ ) :: ans
  !! the difference `obj1 - obj2`
END FUNCTION func_Subtract_Int64_mono
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Subtract a monomial from a `Real32` number
!
! Returns the constant `obj1` minus the monomial `obj2`. The monomial
! has coefficient 1. The result has two terms: the constant `obj1` and
! the monomial with coefficient -1. The variable names come from `obj2`.
!
! Examples
!
! - [test 1](|classes|Polynomial2D/examples/Subtract_test_1.F90)
!
! See also: [[Polynomial2D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Subtract_Real32_mono( obj1, obj2 ) &
  & RESULT( ans )
  REAL( Real32 ), INTENT( IN ) :: obj1
  !! the constant to subtract from
  CLASS( Monomial2D_ ), INTENT( IN ) :: obj2
  !! the monomial to subtract
  TYPE( Polynomial2D_ ) :: ans
  !! the difference `obj1 - obj2`
END FUNCTION func_Subtract_Real32_mono
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Subtract a monomial from a `Real64` number
!
! Returns the constant `obj1` minus the monomial `obj2`. The monomial
! has coefficient 1. The result has two terms: the constant `obj1` and
! the monomial with coefficient -1. The variable names come from `obj2`.
!
! Examples
!
! - [test 1](|classes|Polynomial2D/examples/Subtract_test_1.F90)
!
! See also: [[Polynomial2D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Subtract_Real64_mono( obj1, obj2 )  &
  & RESULT( ans )
  REAL( Real64 ), INTENT( IN ) :: obj1
  !! the constant to subtract from
  CLASS( Monomial2D_ ), INTENT( IN ) :: obj2
  !! the monomial to subtract
  TYPE( Polynomial2D_ ) :: ans
  !! the difference `obj1 - obj2`
END FUNCTION func_Subtract_Real64_mono
END INTERFACE

!----------------------------------------------------------------------------
!                                                   Subtract@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Subtract an `Int8` integer from a polynomial
!
! Returns the polynomial `obj1` minus the constant `obj2`. The result
! holds the terms of `obj1`, followed by the constant term `-obj2`. The
! variable names come from `obj1`.
!
! Examples
!
! - [test 1](|classes|Polynomial2D/examples/Subtract_test_1.F90)
!
! See also: [[Polynomial2D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Subtract_obj_Int8( obj1, obj2 ) RESULT( Ans )
  CLASS( Polynomial2D_ ), INTENT( IN ) :: obj1
  !! the polynomial to subtract from
  INTEGER( Int8 ), INTENT( IN ) :: obj2
  !! the constant to subtract
  TYPE( Polynomial2D_ ) :: ans
  !! the difference `obj1 - obj2`
END FUNCTION func_Subtract_obj_Int8
END INTERFACE

!----------------------------------------------------------------------------
!                                                  Subtract@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Subtract an `Int16` integer from a polynomial
!
! Returns the polynomial `obj1` minus the constant `obj2`. The result
! holds the terms of `obj1`, followed by the constant term `-obj2`. The
! variable names come from `obj1`.
!
! Examples
!
! - [test 1](|classes|Polynomial2D/examples/Subtract_test_1.F90)
!
! See also: [[Polynomial2D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Subtract_obj_Int16( obj1, obj2 ) RESULT( Ans )
  CLASS( Polynomial2D_ ), INTENT( IN ) :: obj1
  !! the polynomial to subtract from
  INTEGER( Int16 ), INTENT( IN ) :: obj2
  !! the constant to subtract
  TYPE( Polynomial2D_ ) :: ans
  !! the difference `obj1 - obj2`
END FUNCTION func_Subtract_obj_Int16
END INTERFACE

!----------------------------------------------------------------------------
!                                                   Subtract@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Subtract an `Int32` integer from a polynomial
!
! Returns the polynomial `obj1` minus the constant `obj2`. The result
! holds the terms of `obj1`, followed by the constant term `-obj2`. The
! variable names come from `obj1`.
!
! Examples
!
! - [test 1](|classes|Polynomial2D/examples/Subtract_test_1.F90)
!
! See also: [[Polynomial2D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Subtract_obj_Int32( obj1, obj2 ) RESULT( Ans )
  CLASS( Polynomial2D_ ), INTENT( IN ) :: obj1
  !! the polynomial to subtract from
  INTEGER( Int32 ), INTENT( IN ) :: obj2
  !! the constant to subtract
  TYPE( Polynomial2D_ ) :: ans
  !! the difference `obj1 - obj2`
END FUNCTION func_Subtract_obj_Int32
END INTERFACE

!----------------------------------------------------------------------------
!                                                   Subtract@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Subtract an `Int64` integer from a polynomial
!
! Returns the polynomial `obj1` minus the constant `obj2`. The result
! holds the terms of `obj1`, followed by the constant term `-obj2`. The
! variable names come from `obj1`.
!
! Examples
!
! - [test 1](|classes|Polynomial2D/examples/Subtract_test_1.F90)
!
! See also: [[Polynomial2D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Subtract_obj_Int64( obj1, obj2 ) RESULT( Ans )
  CLASS( Polynomial2D_ ), INTENT( IN ) :: obj1
  !! the polynomial to subtract from
  INTEGER( Int64 ), INTENT( IN ) :: obj2
  !! the constant to subtract
  TYPE( Polynomial2D_ ) :: ans
  !! the difference `obj1 - obj2`
END FUNCTION func_Subtract_obj_Int64
END INTERFACE

!----------------------------------------------------------------------------
!                                                   Subtract@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Subtract a `Real32` number from a polynomial
!
! Returns the polynomial `obj1` minus the constant `obj2`. The result
! holds the terms of `obj1`, followed by the constant term `-obj2`. The
! variable names come from `obj1`.
!
! Examples
!
! - [test 1](|classes|Polynomial2D/examples/Subtract_test_1.F90)
!
! See also: [[Polynomial2D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Subtract_obj_Real32( obj1, obj2 ) RESULT( Ans )
  CLASS( Polynomial2D_ ), INTENT( IN ) :: obj1
  !! the polynomial to subtract from
  REAL( Real32 ), INTENT( IN ) :: obj2
  !! the constant to subtract
  TYPE( Polynomial2D_ ) :: ans
  !! the difference `obj1 - obj2`
END FUNCTION func_Subtract_obj_Real32
END INTERFACE

!----------------------------------------------------------------------------
!                                                   Subtract@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Subtract a `Real64` number from a polynomial
!
! Returns the polynomial `obj1` minus the constant `obj2`. The result
! holds the terms of `obj1`, followed by the constant term `-obj2`. The
! variable names come from `obj1`.
!
! Examples
!
! - [test 1](|classes|Polynomial2D/examples/Subtract_test_1.F90)
!
! See also: [[Polynomial2D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Subtract_obj_Real64( obj1, obj2 ) RESULT( Ans )
  CLASS( Polynomial2D_ ), INTENT( IN ) :: obj1
  !! the polynomial to subtract from
  REAL( Real64 ), INTENT( IN ) :: obj2
  !! the constant to subtract
  TYPE( Polynomial2D_ ) :: ans
  !! the difference `obj1 - obj2`
END FUNCTION func_Subtract_obj_Real64
END INTERFACE

!----------------------------------------------------------------------------
!                                                   Subtract@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Subtract a polynomial from an `Int8` integer
!
! Returns the constant `obj1` minus the polynomial `obj2`. The result
! holds the terms of `obj2` with their signs reversed, followed by the
! constant term `obj1`. The variable names come from `obj2`.
!
! Examples
!
! - [test 1](|classes|Polynomial2D/examples/Subtract_test_1.F90)
!
! See also: [[Polynomial2D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Subtract_Int8_obj( obj1, obj2 ) RESULT( Ans )
  INTEGER( Int8 ), INTENT( IN ) :: obj1
  !! the constant to subtract from
  CLASS( Polynomial2D_ ), INTENT( IN ) :: obj2
  !! the polynomial to subtract
  TYPE( Polynomial2D_ ) :: ans
  !! the difference `obj1 - obj2`
END FUNCTION func_Subtract_Int8_obj
END INTERFACE

!----------------------------------------------------------------------------
!                                                   Subtract@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Subtract a polynomial from an `Int16` integer
!
! Returns the constant `obj1` minus the polynomial `obj2`. The result
! holds the terms of `obj2` with their signs reversed, followed by the
! constant term `obj1`. The variable names come from `obj2`.
!
! Examples
!
! - [test 1](|classes|Polynomial2D/examples/Subtract_test_1.F90)
!
! See also: [[Polynomial2D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Subtract_Int16_obj( obj1, obj2 ) RESULT( Ans )
  INTEGER( Int16 ), INTENT( IN ) :: obj1
  !! the constant to subtract from
  CLASS( Polynomial2D_ ), INTENT( IN ) :: obj2
  !! the polynomial to subtract
  TYPE( Polynomial2D_ ) :: ans
  !! the difference `obj1 - obj2`
END FUNCTION func_Subtract_Int16_obj
END INTERFACE

!----------------------------------------------------------------------------
!                                                   Subtract@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Subtract a polynomial from an `Int32` integer
!
! Returns the constant `obj1` minus the polynomial `obj2`. The result
! holds the terms of `obj2` with their signs reversed, followed by the
! constant term `obj1`. The variable names come from `obj2`.
!
! Examples
!
! - [test 1](|classes|Polynomial2D/examples/Subtract_test_1.F90)
!
! See also: [[Polynomial2D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Subtract_Int32_obj( obj1, obj2 ) RESULT( Ans )
  INTEGER( Int32 ), INTENT( IN ) :: obj1
  !! the constant to subtract from
  CLASS( Polynomial2D_ ), INTENT( IN ) :: obj2
  !! the polynomial to subtract
  TYPE( Polynomial2D_ ) :: ans
  !! the difference `obj1 - obj2`
END FUNCTION func_Subtract_Int32_obj
END INTERFACE

!----------------------------------------------------------------------------
!                                                   Subtract@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Subtract a polynomial from an `Int64` integer
!
! Returns the constant `obj1` minus the polynomial `obj2`. The result
! holds the terms of `obj2` with their signs reversed, followed by the
! constant term `obj1`. The variable names come from `obj2`.
!
! Examples
!
! - [test 1](|classes|Polynomial2D/examples/Subtract_test_1.F90)
!
! See also: [[Polynomial2D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Subtract_Int64_obj( obj1, obj2 ) RESULT( Ans )
  INTEGER( Int64 ), INTENT( IN ) :: obj1
  !! the constant to subtract from
  CLASS( Polynomial2D_ ), INTENT( IN ) :: obj2
  !! the polynomial to subtract
  TYPE( Polynomial2D_ ) :: ans
  !! the difference `obj1 - obj2`
END FUNCTION func_Subtract_Int64_obj
END INTERFACE

!----------------------------------------------------------------------------
!                                                   Subtract@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Subtract a polynomial from a `Real32` number
!
! Returns the constant `obj1` minus the polynomial `obj2`. The result
! holds the terms of `obj2` with their signs reversed, followed by the
! constant term `obj1`. The variable names come from `obj2`.
!
! Examples
!
! - [test 1](|classes|Polynomial2D/examples/Subtract_test_1.F90)
!
! See also: [[Polynomial2D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Subtract_Real32_obj( obj1, obj2 )  &
  & RESULT( Ans )
  REAL( Real32 ), INTENT( IN ) :: obj1
  !! the constant to subtract from
  CLASS( Polynomial2D_ ), INTENT( IN ) :: obj2
  !! the polynomial to subtract
  TYPE( Polynomial2D_ ) :: ans
  !! the difference `obj1 - obj2`
END FUNCTION func_Subtract_Real32_obj
END INTERFACE

!----------------------------------------------------------------------------
!                                                   Subtract@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Subtract a polynomial from a `Real64` number
!
! Returns the constant `obj1` minus the polynomial `obj2`. The result
! holds the terms of `obj2` with their signs reversed, followed by the
! constant term `obj1`. The variable names come from `obj2`.
!
! Examples
!
! - [test 1](|classes|Polynomial2D/examples/Subtract_test_1.F90)
!
! See also: [[Polynomial2D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Subtract_Real64_obj( obj1, obj2 ) &
  & RESULT( Ans )
  REAL( Real64 ), INTENT( IN ) :: obj1
  !! the constant to subtract from
  CLASS( Polynomial2D_ ), INTENT( IN ) :: obj2
  !! the polynomial to subtract
  TYPE( Polynomial2D_ ) :: ans
  !! the difference `obj1 - obj2`
END FUNCTION func_Subtract_Real64_obj
END INTERFACE
