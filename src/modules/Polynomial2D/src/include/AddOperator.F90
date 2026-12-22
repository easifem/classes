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

INTERFACE OPERATOR(+)
  MODULE PROCEDURE func_Add_mono_mono, func_Add_mono_obj, &
    & func_Add_mono_Int8, func_Add_mono_Int16, &
    & func_Add_mono_Int32, func_Add_mono_Int64, &
    & func_Add_mono_Real32, func_Add_mono_Real64, &
    & func_Add_Int8_mono, func_Add_Int16_mono, &
    & func_Add_Int32_mono, func_Add_Int64_mono, &
    & func_Add_Real32_mono, func_Add_Real64_mono
END INTERFACE OPERATOR(+)

PUBLIC :: OPERATOR(+)

!----------------------------------------------------------------------------
!                                                       Add@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-12
! summary: Add two polynomials with the `+` operator
!
! Returns a polynomial with the terms of `obj1` and of `obj2`. The
! result is built by `Initiate`, so the terms are sorted by the powers
! of the two variables and terms with equal powers are merged. The
! variable names come from `obj1`.
!
! Examples
!
! - [test 1](|classes|Polynomial2D/examples/Add_test_1.F90)
!
! See also: [[Polynomial2D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Add_obj_obj( obj1, obj2 ) RESULT( ans )
  CLASS( Polynomial2D_ ), INTENT( IN ) :: obj1
  !! the first polynomial
  CLASS( Polynomial2D_ ), INTENT( IN ) :: obj2
  !! the second polynomial
  TYPE( Polynomial2D_ ) :: ans
  !! the sum `obj1 + obj2`
END FUNCTION func_Add_obj_obj
END INTERFACE

!----------------------------------------------------------------------------
!                                                       Add@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-12
! summary: Add a polynomial and a monomial
!
! Returns a polynomial with the terms of `obj1` and one term for
! `obj2`. That term has coefficient 1 and the powers of `obj2`. The
! result is built by `Initiate`, so terms with equal powers are
! merged. The variable names come from `obj1`.
!
! Examples
!
! - [test 1](|classes|Polynomial2D/examples/Add_test_1.F90)
!
! See also: [[Polynomial2D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Add_obj_mono( obj1, obj2 ) RESULT( ans )
  CLASS( Polynomial2D_ ), INTENT( IN ) :: obj1
  !! the polynomial
  CLASS( Monomial2D_ ), INTENT( IN ) :: obj2
  !! the monomial
  TYPE( Polynomial2D_ ) :: ans
  !! the sum `obj1 + obj2`
END FUNCTION func_Add_obj_mono
END INTERFACE

!----------------------------------------------------------------------------
!                                                       Add@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-12
! summary: Add a monomial and a polynomial
!
! Returns a polynomial with the terms of `obj2` and one term for
! `obj1`. That term has coefficient 1 and the powers of `obj1`. The
! result is built by `Initiate`, so terms with equal powers are
! merged. The variable names come from `obj1`.
!
! Examples
!
! - [test 1](|classes|Polynomial2D/examples/Add_test_1.F90)
!
! See also: [[Polynomial2D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Add_mono_obj( obj1, obj2 ) RESULT( ans )
  CLASS( Monomial2D_ ), INTENT( IN ) :: obj1
  !! the monomial
  CLASS( Polynomial2D_ ), INTENT( IN ) :: obj2
  !! the polynomial
  TYPE( Polynomial2D_ ) :: ans
  !! the sum `obj1 + obj2`
END FUNCTION func_Add_mono_obj
END INTERFACE

!----------------------------------------------------------------------------
!                                                       Add@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-12
! summary: Add two monomials to get a polynomial
!
! Returns a polynomial with two terms. Each term has coefficient 1 and
! the powers of one monomial. The variable names come from `obj1`.
!
! Examples
!
! - [test 1](|classes|Polynomial2D/examples/Add_test_1.F90)
!
! See also: [[Polynomial2D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Add_mono_mono( obj1, obj2 ) RESULT( ans )
  CLASS( Monomial2D_ ), INTENT( IN ) :: obj1
  !! the first monomial
  CLASS( Monomial2D_ ), INTENT( IN ) :: obj2
  !! the second monomial
  TYPE( Polynomial2D_ ) :: ans
  !! the sum `obj1 + obj2`
END FUNCTION func_Add_mono_mono
END INTERFACE

!----------------------------------------------------------------------------
!                                                       Add@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-12
! summary: Add a monomial and an `Int8` integer
!
! Returns a polynomial with two terms. The first term is the constant
! `obj2`. The second term has coefficient 1 and the powers of `obj1`.
! The variable names come from `obj1`.
!
! Examples
!
! - [test 1](|classes|Polynomial2D/examples/Add_test_1.F90)
!
! See also: [[Polynomial2D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Add_mono_Int8( obj1, obj2 ) RESULT( ans )
  CLASS( Monomial2D_ ), INTENT( IN ) :: obj1
  !! the monomial
  INTEGER( Int8 ), INTENT( IN ) :: obj2
  !! the constant to add
  TYPE( Polynomial2D_ ) :: ans
  !! the sum `obj1 + obj2`
END FUNCTION func_Add_mono_Int8
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-12
! summary: Add a monomial and an `Int16` integer
!
! Returns a polynomial with two terms. The first term is the constant
! `obj2`. The second term has coefficient 1 and the powers of `obj1`.
! The variable names come from `obj1`.
!
! Examples
!
! - [test 1](|classes|Polynomial2D/examples/Add_test_1.F90)
!
! See also: [[Polynomial2D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Add_mono_Int16( obj1, obj2 ) RESULT( ans )
  CLASS( Monomial2D_ ), INTENT( IN ) :: obj1
  !! the monomial
  INTEGER( Int16 ), INTENT( IN ) :: obj2
  !! the constant to add
  TYPE( Polynomial2D_ ) :: ans
  !! the sum `obj1 + obj2`
END FUNCTION func_Add_mono_Int16
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-12
! summary: Add a monomial and an `Int32` integer
!
! Returns a polynomial with two terms. The first term is the constant
! `obj2`. The second term has coefficient 1 and the powers of `obj1`.
! The variable names come from `obj1`.
!
! Examples
!
! - [test 1](|classes|Polynomial2D/examples/Add_test_1.F90)
!
! See also: [[Polynomial2D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Add_mono_Int32( obj1, obj2 ) RESULT( ans )
  CLASS( Monomial2D_ ), INTENT( IN ) :: obj1
  !! the monomial
  INTEGER( Int32 ), INTENT( IN ) :: obj2
  !! the constant to add
  TYPE( Polynomial2D_ ) :: ans
  !! the sum `obj1 + obj2`
END FUNCTION func_Add_mono_Int32
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-12
! summary: Add a monomial and an `Int64` integer
!
! Returns a polynomial with two terms. The first term is the constant
! `obj2`. The second term has coefficient 1 and the powers of `obj1`.
! The variable names come from `obj1`.
!
! Examples
!
! - [test 1](|classes|Polynomial2D/examples/Add_test_1.F90)
!
! See also: [[Polynomial2D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Add_mono_Int64( obj1, obj2 ) RESULT( ans )
  CLASS( Monomial2D_ ), INTENT( IN ) :: obj1
  !! the monomial
  INTEGER( Int64 ), INTENT( IN ) :: obj2
  !! the constant to add
  TYPE( Polynomial2D_ ) :: ans
  !! the sum `obj1 + obj2`
END FUNCTION func_Add_mono_Int64
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-12
! summary: Add a monomial and a `Real32` number
!
! Returns a polynomial with two terms. The first term is the constant
! `obj2`. The second term has coefficient 1 and the powers of `obj1`.
! The variable names come from `obj1`.
!
! Examples
!
! - [test 1](|classes|Polynomial2D/examples/Add_test_1.F90)
!
! See also: [[Polynomial2D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Add_mono_Real32( obj1, obj2 ) RESULT( ans )
  CLASS( Monomial2D_ ), INTENT( IN ) :: obj1
  !! the monomial
  REAL( Real32 ), INTENT( IN ) :: obj2
  !! the constant to add
  TYPE( Polynomial2D_ ) :: ans
  !! the sum `obj1 + obj2`
END FUNCTION func_Add_mono_Real32
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-12
! summary: Add a monomial and a `Real64` number
!
! Returns a polynomial with two terms. The first term is the constant
! `obj2`. The second term has coefficient 1 and the powers of `obj1`.
! The variable names come from `obj1`.
!
! Examples
!
! - [test 1](|classes|Polynomial2D/examples/Add_test_1.F90)
!
! See also: [[Polynomial2D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Add_mono_Real64( obj1, obj2 ) RESULT( ans )
  CLASS( Monomial2D_ ), INTENT( IN ) :: obj1
  !! the monomial
  REAL( Real64 ), INTENT( IN ) :: obj2
  !! the constant to add
  TYPE( Polynomial2D_ ) :: ans
  !! the sum `obj1 + obj2`
END FUNCTION func_Add_mono_Real64
END INTERFACE

!----------------------------------------------------------------------------
!                                                       Add@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Add an `Int8` integer and a monomial
!
! Returns a polynomial with two terms. The first term is the constant
! `obj1`. The second term has coefficient 1 and the powers of `obj2`.
! The variable names come from `obj2`.
!
! Examples
!
! - [test 1](|classes|Polynomial2D/examples/Add_test_1.F90)
!
! See also: [[Polynomial2D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Add_Int8_mono( obj1, obj2 ) RESULT( ans )
  INTEGER( Int8 ), INTENT( IN ) :: obj1
  !! the constant to add
  CLASS( Monomial2D_ ), INTENT( IN ) :: obj2
  !! the monomial
  TYPE( Polynomial2D_ ) :: ans
  !! the sum `obj1 + obj2`
END FUNCTION func_Add_Int8_mono
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------


!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Add an `Int16` integer and a monomial
!
! Returns a polynomial with two terms. The first term is the constant
! `obj1`. The second term has coefficient 1 and the powers of `obj2`.
! The variable names come from `obj2`.
!
! Examples
!
! - [test 1](|classes|Polynomial2D/examples/Add_test_1.F90)
!
! See also: [[Polynomial2D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Add_Int16_mono( obj1, obj2 ) RESULT( ans )
  INTEGER( Int16 ), INTENT( IN ) :: obj1
  !! the constant to add
  CLASS( Monomial2D_ ), INTENT( IN ) :: obj2
  !! the monomial
  TYPE( Polynomial2D_ ) :: ans
  !! the sum `obj1 + obj2`
END FUNCTION func_Add_Int16_mono
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------


!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Add an `Int32` integer and a monomial
!
! Returns a polynomial with two terms. The first term is the constant
! `obj1`. The second term has coefficient 1 and the powers of `obj2`.
! The variable names come from `obj2`.
!
! Examples
!
! - [test 1](|classes|Polynomial2D/examples/Add_test_1.F90)
!
! See also: [[Polynomial2D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Add_Int32_mono( obj1, obj2 ) RESULT( ans )
  INTEGER( Int32 ), INTENT( IN ) :: obj1
  !! the constant to add
  CLASS( Monomial2D_ ), INTENT( IN ) :: obj2
  !! the monomial
  TYPE( Polynomial2D_ ) :: ans
  !! the sum `obj1 + obj2`
END FUNCTION func_Add_Int32_mono
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------


!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Add an `Int64` integer and a monomial
!
! Returns a polynomial with two terms. The first term is the constant
! `obj1`. The second term has coefficient 1 and the powers of `obj2`.
! The variable names come from `obj2`.
!
! Examples
!
! - [test 1](|classes|Polynomial2D/examples/Add_test_1.F90)
!
! See also: [[Polynomial2D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Add_Int64_mono( obj1, obj2 ) RESULT( ans )
  INTEGER( Int64 ), INTENT( IN ) :: obj1
  !! the constant to add
  CLASS( Monomial2D_ ), INTENT( IN ) :: obj2
  !! the monomial
  TYPE( Polynomial2D_ ) :: ans
  !! the sum `obj1 + obj2`
END FUNCTION func_Add_Int64_mono
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------


!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Add a `Real32` number and a monomial
!
! Returns a polynomial with two terms. The first term is the constant
! `obj1`. The second term has coefficient 1 and the powers of `obj2`.
! The variable names come from `obj2`.
!
! Examples
!
! - [test 1](|classes|Polynomial2D/examples/Add_test_1.F90)
!
! See also: [[Polynomial2D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Add_Real32_mono( obj1, obj2 ) RESULT( ans )
  REAL( Real32 ), INTENT( IN ) :: obj1
  !! the constant to add
  CLASS( Monomial2D_ ), INTENT( IN ) :: obj2
  !! the monomial
  TYPE( Polynomial2D_ ) :: ans
  !! the sum `obj1 + obj2`
END FUNCTION func_Add_Real32_mono
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Add a `Real64` number and a monomial
!
! Returns a polynomial with two terms. The first term is the constant
! `obj1`. The second term has coefficient 1 and the powers of `obj2`.
! The variable names come from `obj2`.
!
! Examples
!
! - [test 1](|classes|Polynomial2D/examples/Add_test_1.F90)
!
! See also: [[Polynomial2D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Add_Real64_mono( obj1, obj2 ) RESULT( ans )
  REAL( Real64 ), INTENT( IN ) :: obj1
  !! the constant to add
  CLASS( Monomial2D_ ), INTENT( IN ) :: obj2
  !! the monomial
  TYPE( Polynomial2D_ ) :: ans
  !! the sum `obj1 + obj2`
END FUNCTION func_Add_Real64_mono
END INTERFACE

!----------------------------------------------------------------------------
!                                                       Add@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Add a polynomial and an `Int8` integer
!
! Returns the polynomial `obj1` plus the constant `obj2`. The constant
! joins any existing constant term of `obj1`. The variable names come
! from `obj1`.
!
! Examples
!
! - [test 1](|classes|Polynomial2D/examples/Add_test_1.F90)
!
! See also: [[Polynomial2D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Add_obj_Int8( obj1, obj2 ) RESULT( Ans )
  CLASS( Polynomial2D_ ), INTENT( IN ) :: obj1
  !! the polynomial
  INTEGER( Int8 ), INTENT( IN ) :: obj2
  !! the constant to add
  TYPE( Polynomial2D_ ) :: ans
  !! the sum `obj1 + obj2`
END FUNCTION func_Add_obj_Int8
END INTERFACE

!----------------------------------------------------------------------------
!                                                       Add@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Add a polynomial and an `Int16` integer
!
! Returns the polynomial `obj1` plus the constant `obj2`. The constant
! joins any existing constant term of `obj1`. The variable names come
! from `obj1`.
!
! Examples
!
! - [test 1](|classes|Polynomial2D/examples/Add_test_1.F90)
!
! See also: [[Polynomial2D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Add_obj_Int16( obj1, obj2 ) RESULT( Ans )
  CLASS( Polynomial2D_ ), INTENT( IN ) :: obj1
  !! the polynomial
  INTEGER( Int16 ), INTENT( IN ) :: obj2
  !! the constant to add
  TYPE( Polynomial2D_ ) :: ans
  !! the sum `obj1 + obj2`
END FUNCTION func_Add_obj_Int16
END INTERFACE

!----------------------------------------------------------------------------
!                                                       Add@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Add a polynomial and an `Int32` integer
!
! Returns the polynomial `obj1` plus the constant `obj2`. The constant
! joins any existing constant term of `obj1`. The variable names come
! from `obj1`.
!
! Examples
!
! - [test 1](|classes|Polynomial2D/examples/Add_test_1.F90)
!
! See also: [[Polynomial2D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Add_obj_Int32( obj1, obj2 ) RESULT( Ans )
  CLASS( Polynomial2D_ ), INTENT( IN ) :: obj1
  !! the polynomial
  INTEGER( Int32 ), INTENT( IN ) :: obj2
  !! the constant to add
  TYPE( Polynomial2D_ ) :: ans
  !! the sum `obj1 + obj2`
END FUNCTION func_Add_obj_Int32
END INTERFACE

!----------------------------------------------------------------------------
!                                                       Add@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Add a polynomial and an `Int64` integer
!
! Returns the polynomial `obj1` plus the constant `obj2`. The constant
! joins any existing constant term of `obj1`. The variable names come
! from `obj1`.
!
! Examples
!
! - [test 1](|classes|Polynomial2D/examples/Add_test_1.F90)
!
! See also: [[Polynomial2D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Add_obj_Int64( obj1, obj2 ) RESULT( Ans )
  CLASS( Polynomial2D_ ), INTENT( IN ) :: obj1
  !! the polynomial
  INTEGER( Int64 ), INTENT( IN ) :: obj2
  !! the constant to add
  TYPE( Polynomial2D_ ) :: ans
  !! the sum `obj1 + obj2`
END FUNCTION func_Add_obj_Int64
END INTERFACE

!----------------------------------------------------------------------------
!                                                       Add@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Add a polynomial and a `Real32` number
!
! Returns the polynomial `obj1` plus the constant `obj2`. The constant
! joins any existing constant term of `obj1`. The variable names come
! from `obj1`.
!
! Examples
!
! - [test 1](|classes|Polynomial2D/examples/Add_test_1.F90)
!
! See also: [[Polynomial2D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Add_obj_Real32( obj1, obj2 ) RESULT( Ans )
  CLASS( Polynomial2D_ ), INTENT( IN ) :: obj1
  !! the polynomial
  REAL( Real32 ), INTENT( IN ) :: obj2
  !! the constant to add
  TYPE( Polynomial2D_ ) :: ans
  !! the sum `obj1 + obj2`
END FUNCTION func_Add_obj_Real32
END INTERFACE

!----------------------------------------------------------------------------
!                                                       Add@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Add a polynomial and a `Real64` number
!
! Returns the polynomial `obj1` plus the constant `obj2`. The constant
! joins any existing constant term of `obj1`. The variable names come
! from `obj1`.
!
! Examples
!
! - [test 1](|classes|Polynomial2D/examples/Add_test_1.F90)
!
! See also: [[Polynomial2D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Add_obj_Real64( obj1, obj2 ) RESULT( Ans )
  CLASS( Polynomial2D_ ), INTENT( IN ) :: obj1
  !! the polynomial
  REAL( Real64 ), INTENT( IN ) :: obj2
  !! the constant to add
  TYPE( Polynomial2D_ ) :: ans
  !! the sum `obj1 + obj2`
END FUNCTION func_Add_obj_Real64
END INTERFACE

!----------------------------------------------------------------------------
!                                                       Add@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Add an `Int8` integer and a polynomial
!
! Returns the constant `obj1` plus the polynomial `obj2`. The constant
! joins any existing constant term of `obj2`. The variable names come
! from `obj2`.
!
! Examples
!
! - [test 1](|classes|Polynomial2D/examples/Add_test_1.F90)
!
! See also: [[Polynomial2D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Add_Int8_obj( obj1, obj2 ) RESULT( Ans )
  INTEGER( Int8 ), INTENT( IN ) :: obj1
  !! the constant to add
  CLASS( Polynomial2D_ ), INTENT( IN ) :: obj2
  !! the polynomial
  TYPE( Polynomial2D_ ) :: ans
  !! the sum `obj1 + obj2`
END FUNCTION func_Add_Int8_obj
END INTERFACE

!----------------------------------------------------------------------------
!                                                       Add@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Add an `Int16` integer and a polynomial
!
! Returns the constant `obj1` plus the polynomial `obj2`. The constant
! joins any existing constant term of `obj2`. The variable names come
! from `obj2`.
!
! Examples
!
! - [test 1](|classes|Polynomial2D/examples/Add_test_1.F90)
!
! See also: [[Polynomial2D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Add_Int16_obj( obj1, obj2 ) RESULT( Ans )
  INTEGER( Int16 ), INTENT( IN ) :: obj1
  !! the constant to add
  CLASS( Polynomial2D_ ), INTENT( IN ) :: obj2
  !! the polynomial
  TYPE( Polynomial2D_ ) :: ans
  !! the sum `obj1 + obj2`
END FUNCTION func_Add_Int16_obj
END INTERFACE

!----------------------------------------------------------------------------
!                                                       Add@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Add an `Int32` integer and a polynomial
!
! Returns the constant `obj1` plus the polynomial `obj2`. The constant
! joins any existing constant term of `obj2`. The variable names come
! from `obj2`.
!
! Examples
!
! - [test 1](|classes|Polynomial2D/examples/Add_test_1.F90)
!
! See also: [[Polynomial2D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Add_Int32_obj( obj1, obj2 ) RESULT( Ans )
  INTEGER( Int32 ), INTENT( IN ) :: obj1
  !! the constant to add
  CLASS( Polynomial2D_ ), INTENT( IN ) :: obj2
  !! the polynomial
  TYPE( Polynomial2D_ ) :: ans
  !! the sum `obj1 + obj2`
END FUNCTION func_Add_Int32_obj
END INTERFACE

!----------------------------------------------------------------------------
!                                                       Add@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Add an `Int64` integer and a polynomial
!
! Returns the constant `obj1` plus the polynomial `obj2`. The constant
! joins any existing constant term of `obj2`. The variable names come
! from `obj2`. The constant is converted to `REAL(DFP)`.
!
! Examples
!
! - [test 1](|classes|Polynomial2D/examples/Add_test_1.F90)
!
! See also: [[Polynomial2D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Add_Int64_obj( obj1, obj2 ) RESULT( Ans )
  INTEGER( Int64 ), INTENT( IN ) :: obj1
  !! the constant to add
  CLASS( Polynomial2D_ ), INTENT( IN ) :: obj2
  !! the polynomial
  TYPE( Polynomial2D_ ) :: ans
  !! the sum `obj1 + obj2`
END FUNCTION func_Add_Int64_obj
END INTERFACE

!----------------------------------------------------------------------------
!                                                       Add@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Add a `Real32` number and a polynomial
!
! Returns the constant `obj1` plus the polynomial `obj2`. The constant
! joins any existing constant term of `obj2`. The variable names come
! from `obj2`. The constant is converted to `REAL(DFP)`.
!
! Examples
!
! - [test 1](|classes|Polynomial2D/examples/Add_test_1.F90)
!
! See also: [[Polynomial2D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Add_Real32_obj( obj1, obj2 ) RESULT( Ans )
  REAL( Real32 ), INTENT( IN ) :: obj1
  !! the constant to add
  CLASS( Polynomial2D_ ), INTENT( IN ) :: obj2
  !! the polynomial
  TYPE( Polynomial2D_ ) :: ans
  !! the sum `obj1 + obj2`
END FUNCTION func_Add_Real32_obj
END INTERFACE

!----------------------------------------------------------------------------
!                                                       Add@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Add a `Real64` number and a polynomial
!
! Returns the constant `obj1` plus the polynomial `obj2`. The constant
! joins any existing constant term of `obj2`. The variable names come
! from `obj2`. The constant is converted to `REAL(DFP)`.
!
! Examples
!
! - [test 1](|classes|Polynomial2D/examples/Add_test_1.F90)
!
! See also: [[Polynomial2D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Add_Real64_obj( obj1, obj2 ) RESULT( Ans )
  REAL( Real64 ), INTENT( IN ) :: obj1
  !! the constant to add
  CLASS( Polynomial2D_ ), INTENT( IN ) :: obj2
  !! the polynomial
  TYPE( Polynomial2D_ ) :: ans
  !! the sum `obj1 + obj2`
END FUNCTION func_Add_Real64_obj
END INTERFACE
