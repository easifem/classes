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
! summary: Multiplies two polynomials
!
! Returns the product `obj1 * obj2` as a new polynomial.
! It multiplies every term of `obj1` by every term of `obj2`.
! The result takes the variable names of `obj1`.
!
! @bug
! `Initiate` merges like terms when they are neighbours after its
! sort. The sort uses the power of `x` alone. The product can hold
! unmerged like terms. For example, `(x + y) * (x + y)` can keep two
! separate `x y` terms.
! @endbug
!
! Returns:
!   ans : `Polynomial3D_` - the product
!
! Examples
!
! - [test 1](|classes|Polynomial3D/examples/Multiplication_test_1.F90)
!
! See also: [[Polynomial3D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Multiplication_obj_obj( obj1, obj2 )&
  & RESULT( ans )
  CLASS( Polynomial3D_ ), INTENT( IN ) :: obj1
  !! the first polynomial
  CLASS( Polynomial3D_ ), INTENT( IN ) :: obj2
  !! the second polynomial
  TYPE( Polynomial3D_ ) :: ans
  !! the product
END FUNCTION func_Multiplication_obj_obj
END INTERFACE

!----------------------------------------------------------------------------
!                                             Multiplication@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-12
! summary: Multiplies a polynomial by a monomial
!
! Returns the product `obj1 * obj2` as a new polynomial.
! The result has the coefficients of `obj1`.
! It adds the degree of `obj2` to the degree of every term.
! The result takes the variable names of `obj1`.
!
! Returns:
!   ans : `Polynomial3D_` - the product
!
! Examples
!
! - [test 1](|classes|Polynomial3D/examples/Multiplication_test_1.F90)
!
! See also: [[Polynomial3D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Multiplication_obj_mono( obj1, obj2 ) &
  & RESULT( ans )
  CLASS( Polynomial3D_ ), INTENT( IN ) :: obj1
  !! the polynomial
  CLASS( Monomial3D_ ), INTENT( IN ) :: obj2
  !! the monomial
  TYPE( Polynomial3D_ ) :: ans
  !! the product
END FUNCTION func_Multiplication_obj_mono
END INTERFACE

!----------------------------------------------------------------------------
!                                             Multiplication@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-12
! summary: Multiplies a monomial by a polynomial
!
! Returns the product `obj1 * obj2` as a new polynomial.
! The result has the coefficients of `obj2`.
! It adds the degree of `obj1` to the degree of every term.
! The result takes the variable names of `obj1`.
!
! Returns:
!   ans : `Polynomial3D_` - the product
!
! Examples
!
! - [test 1](|classes|Polynomial3D/examples/Multiplication_test_1.F90)
!
! See also: [[Polynomial3D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Multiplication_mono_obj( obj1, obj2 ) &
  & RESULT( ans )
  CLASS( Monomial3D_ ), INTENT( IN ) :: obj1
  !! the monomial
  CLASS( Polynomial3D_ ), INTENT( IN ) :: obj2
  !! the polynomial
  TYPE( Polynomial3D_ ) :: ans
  !! the product
END FUNCTION func_Multiplication_mono_obj
END INTERFACE

!----------------------------------------------------------------------------
!                                             Multiplication@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-12
! summary: Multiplies two monomials
!
! Returns the product `obj1 * obj2` as a new polynomial.
! The result has one term with coefficient 1.
! Its degree is the sum of the degrees of `obj1` and `obj2`.
! The result takes the variable names of `obj1`.
!
! Returns:
!   ans : `Polynomial3D_` - the product
!
! Examples
!
! - [test 1](|classes|Polynomial3D/examples/Multiplication_test_1.F90)
!
! See also: [[Polynomial3D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Multiplication_mono_mono( obj1, obj2 ) &
  & RESULT( ans )
  CLASS( Monomial3D_ ), INTENT( IN ) :: obj1
  !! the first monomial
  CLASS( Monomial3D_ ), INTENT( IN ) :: obj2
  !! the second monomial
  TYPE( Polynomial3D_ ) :: ans
  !! the product
END FUNCTION func_Multiplication_mono_mono
END INTERFACE

!----------------------------------------------------------------------------
!                                             Multiplication@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-12
! summary: Multiplies a monomial by an `Int8` scalar
!
! Returns the product `obj1 * obj2` as a new polynomial.
! The result has one term with the degree of `obj1`.
! Its coefficient is `obj2`.
! The result takes the variable names of `obj1`.
!
! Returns:
!   ans : `Polynomial3D_` - the product
!
! Examples
!
! - [test 1](|classes|Polynomial3D/examples/Multiplication_test_1.F90)
!
! See also: [[Polynomial3D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Multiplication_mono_Int8( obj1, obj2 ) &
  & RESULT( ans )
  CLASS( Monomial3D_ ), INTENT( IN ) :: obj1
  !! the monomial
  INTEGER( Int8 ), INTENT( IN ) :: obj2
  !! the scalar
  TYPE( Polynomial3D_ ) :: ans
  !! the product
END FUNCTION func_Multiplication_mono_Int8
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-12
! summary: Multiplies a monomial by an `Int16` scalar
!
! Returns the product `obj1 * obj2` as a new polynomial.
! The result has one term with the degree of `obj1`.
! Its coefficient is `obj2`.
! The result takes the variable names of `obj1`.
!
! Returns:
!   ans : `Polynomial3D_` - the product
!
! Examples
!
! - [test 1](|classes|Polynomial3D/examples/Multiplication_test_1.F90)
!
! See also: [[Polynomial3D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Multiplication_mono_Int16( obj1, obj2 )  &
  & RESULT( ans )
  CLASS( Monomial3D_ ), INTENT( IN ) :: obj1
  !! the monomial
  INTEGER( Int16 ), INTENT( IN ) :: obj2
  !! the scalar
  TYPE( Polynomial3D_ ) :: ans
  !! the product
END FUNCTION func_Multiplication_mono_Int16
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-12
! summary: Multiplies a monomial by an `Int32` scalar
!
! Returns the product `obj1 * obj2` as a new polynomial.
! The result has one term with the degree of `obj1`.
! Its coefficient is `obj2`.
! The result takes the variable names of `obj1`.
!
! Returns:
!   ans : `Polynomial3D_` - the product
!
! Examples
!
! - [test 1](|classes|Polynomial3D/examples/Multiplication_test_1.F90)
!
! See also: [[Polynomial3D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Multiplication_mono_Int32( obj1, obj2 ) &
  & RESULT( ans )
  CLASS( Monomial3D_ ), INTENT( IN ) :: obj1
  !! the monomial
  INTEGER( Int32 ), INTENT( IN ) :: obj2
  !! the scalar
  TYPE( Polynomial3D_ ) :: ans
  !! the product
END FUNCTION func_Multiplication_mono_Int32
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-12
! summary: Multiplies a monomial by an `Int64` scalar
!
! Returns the product `obj1 * obj2` as a new polynomial.
! The result has one term with the degree of `obj1`.
! Its coefficient is `obj2`.
! The result takes the variable names of `obj1`.
!
! Returns:
!   ans : `Polynomial3D_` - the product
!
! Examples
!
! - [test 1](|classes|Polynomial3D/examples/Multiplication_test_1.F90)
!
! See also: [[Polynomial3D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Multiplication_mono_Int64( obj1, obj2 ) &
  & RESULT( ans )
  CLASS( Monomial3D_ ), INTENT( IN ) :: obj1
  !! the monomial
  INTEGER( Int64 ), INTENT( IN ) :: obj2
  !! the scalar
  TYPE( Polynomial3D_ ) :: ans
  !! the product
END FUNCTION func_Multiplication_mono_Int64
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-12
! summary: Multiplies a monomial by a `Real32` scalar
!
! Returns the product `obj1 * obj2` as a new polynomial.
! The result has one term with the degree of `obj1`.
! Its coefficient is `obj2`, stored in double precision.
! The result takes the variable names of `obj1`.
!
! Returns:
!   ans : `Polynomial3D_` - the product
!
! Examples
!
! - [test 1](|classes|Polynomial3D/examples/Multiplication_test_1.F90)
!
! See also: [[Polynomial3D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Multiplication_mono_Real32( obj1, obj2 ) &
  & RESULT( ans )
  CLASS( Monomial3D_ ), INTENT( IN ) :: obj1
  !! the monomial
  REAL( Real32 ), INTENT( IN ) :: obj2
  !! the scalar
  TYPE( Polynomial3D_ ) :: ans
  !! the product
END FUNCTION func_Multiplication_mono_Real32
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-12
! summary: Multiplies a monomial by a `Real64` scalar
!
! Returns the product `obj1 * obj2` as a new polynomial.
! The result has one term with the degree of `obj1`.
! Its coefficient is `obj2`.
! The result takes the variable names of `obj1`.
!
! Returns:
!   ans : `Polynomial3D_` - the product
!
! Examples
!
! - [test 1](|classes|Polynomial3D/examples/Multiplication_test_1.F90)
!
! See also: [[Polynomial3D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Multiplication_mono_Real64( obj1, obj2 ) &
  & RESULT( ans )
  CLASS( Monomial3D_ ), INTENT( IN ) :: obj1
  !! the monomial
  REAL( Real64 ), INTENT( IN ) :: obj2
  !! the scalar
  TYPE( Polynomial3D_ ) :: ans
  !! the product
END FUNCTION func_Multiplication_mono_Real64
END INTERFACE

!----------------------------------------------------------------------------
!                                             Multiplication@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Multiplies an `Int8` scalar by a monomial
!
! Returns the product `obj1 * obj2` as a new polynomial.
! The result has one term with the degree of `obj2`.
! Its coefficient is `obj1`.
! The result takes the variable names of `obj2`.
!
! Returns:
!   ans : `Polynomial3D_` - the product
!
! Examples
!
! - [test 1](|classes|Polynomial3D/examples/Multiplication_test_1.F90)
!
! See also: [[Polynomial3D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Multiplication_Int8_mono( obj1, obj2 ) &
  & RESULT( ans )
  INTEGER( Int8 ), INTENT( IN ) :: obj1
  !! the scalar
  CLASS( Monomial3D_ ), INTENT( IN ) :: obj2
  !! the monomial
  TYPE( Polynomial3D_ ) :: ans
  !! the product
END FUNCTION func_Multiplication_Int8_mono
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Multiplies an `Int16` scalar by a monomial
!
! Returns the product `obj1 * obj2` as a new polynomial.
! The result has one term with the degree of `obj2`.
! Its coefficient is `obj1`.
! The result takes the variable names of `obj2`.
!
! Returns:
!   ans : `Polynomial3D_` - the product
!
! Examples
!
! - [test 1](|classes|Polynomial3D/examples/Multiplication_test_1.F90)
!
! See also: [[Polynomial3D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Multiplication_Int16_mono( obj1, obj2 ) &
  & RESULT( ans )
  INTEGER( Int16 ), INTENT( IN ) :: obj1
  !! the scalar
  CLASS( Monomial3D_ ), INTENT( IN ) :: obj2
  !! the monomial
  TYPE( Polynomial3D_ ) :: ans
  !! the product
END FUNCTION func_Multiplication_Int16_mono
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Multiplies an `Int32` scalar by a monomial
!
! Returns the product `obj1 * obj2` as a new polynomial.
! The result has one term with the degree of `obj2`.
! Its coefficient is `obj1`.
! The result takes the variable names of `obj2`.
!
! Returns:
!   ans : `Polynomial3D_` - the product
!
! Examples
!
! - [test 1](|classes|Polynomial3D/examples/Multiplication_test_1.F90)
!
! See also: [[Polynomial3D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Multiplication_Int32_mono( obj1, obj2 ) &
  & RESULT( ans )
  INTEGER( Int32 ), INTENT( IN ) :: obj1
  !! the scalar
  CLASS( Monomial3D_ ), INTENT( IN ) :: obj2
  !! the monomial
  TYPE( Polynomial3D_ ) :: ans
  !! the product
END FUNCTION func_Multiplication_Int32_mono
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Multiplies an `Int64` scalar by a monomial
!
! Returns the product `obj1 * obj2` as a new polynomial.
! The result has one term with the degree of `obj2`.
! Its coefficient is `obj1`.
! The result takes the variable names of `obj2`.
!
! Returns:
!   ans : `Polynomial3D_` - the product
!
! Examples
!
! - [test 1](|classes|Polynomial3D/examples/Multiplication_test_1.F90)
!
! See also: [[Polynomial3D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Multiplication_Int64_mono( obj1, obj2 ) &
  & RESULT( ans )
  INTEGER( Int64 ), INTENT( IN ) :: obj1
  !! the scalar
  CLASS( Monomial3D_ ), INTENT( IN ) :: obj2
  !! the monomial
  TYPE( Polynomial3D_ ) :: ans
  !! the product
END FUNCTION func_Multiplication_Int64_mono
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Multiplies a `Real32` scalar by a monomial
!
! Returns the product `obj1 * obj2` as a new polynomial.
! The result has one term with the degree of `obj2`.
! Its coefficient is `obj1`, stored in double precision.
! The result takes the variable names of `obj2`.
!
! Returns:
!   ans : `Polynomial3D_` - the product
!
! Examples
!
! - [test 1](|classes|Polynomial3D/examples/Multiplication_test_1.F90)
!
! See also: [[Polynomial3D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Multiplication_Real32_mono( obj1, obj2 ) &
  & RESULT( ans )
  REAL( Real32 ), INTENT( IN ) :: obj1
  !! the scalar
  CLASS( Monomial3D_ ), INTENT( IN ) :: obj2
  !! the monomial
  TYPE( Polynomial3D_ ) :: ans
  !! the product
END FUNCTION func_Multiplication_Real32_mono
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Multiplies a `Real64` scalar by a monomial
!
! Returns the product `obj1 * obj2` as a new polynomial.
! The result has one term with the degree of `obj2`.
! Its coefficient is `obj1`.
! The result takes the variable names of `obj2`.
!
! Returns:
!   ans : `Polynomial3D_` - the product
!
! Examples
!
! - [test 1](|classes|Polynomial3D/examples/Multiplication_test_1.F90)
!
! See also: [[Polynomial3D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Multiplication_Real64_mono( obj1, obj2 ) &
  & RESULT( ans )
  REAL( Real64 ), INTENT( IN ) :: obj1
  !! the scalar
  CLASS( Monomial3D_ ), INTENT( IN ) :: obj2
  !! the monomial
  TYPE( Polynomial3D_ ) :: ans
  !! the product
END FUNCTION func_Multiplication_Real64_mono
END INTERFACE

!----------------------------------------------------------------------------
!                                             Multiplication@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Multiplies a polynomial by an `Int8` scalar
!
! Returns the product `obj1 * obj2` as a new polynomial.
! The result multiplies each coefficient of `obj1` by `obj2`.
! The degrees and variable names stay the same.
!
! Returns:
!   ans : `Polynomial3D_` - the product
!
! Examples
!
! - [test 1](|classes|Polynomial3D/examples/Multiplication_test_1.F90)
!
! See also: [[Polynomial3D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Multiplication_obj_Int8( obj1, obj2 ) &
  & RESULT( Ans )
  CLASS( Polynomial3D_ ), INTENT( IN ) :: obj1
  !! the polynomial
  INTEGER( Int8 ), INTENT( IN ) :: obj2
  !! the scalar
  TYPE( Polynomial3D_ ) :: ans
  !! the product
END FUNCTION func_Multiplication_obj_Int8
END INTERFACE

!----------------------------------------------------------------------------
!                                              Multiplication@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Multiplies a polynomial by an `Int16` scalar
!
! Returns the product `obj1 * obj2` as a new polynomial.
! The result multiplies each coefficient of `obj1` by `obj2`.
! The degrees and variable names stay the same.
!
! Returns:
!   ans : `Polynomial3D_` - the product
!
! Examples
!
! - [test 1](|classes|Polynomial3D/examples/Multiplication_test_1.F90)
!
! See also: [[Polynomial3D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Multiplication_obj_Int16( obj1, obj2 ) &
  & RESULT( Ans )
  CLASS( Polynomial3D_ ), INTENT( IN ) :: obj1
  !! the polynomial
  INTEGER( Int16 ), INTENT( IN ) :: obj2
  !! the scalar
  TYPE( Polynomial3D_ ) :: ans
  !! the product
END FUNCTION func_Multiplication_obj_Int16
END INTERFACE

!----------------------------------------------------------------------------
!                                             Multiplication@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Multiplies a polynomial by an `Int32` scalar
!
! Returns the product `obj1 * obj2` as a new polynomial.
! The result multiplies each coefficient of `obj1` by `obj2`.
! The degrees and variable names stay the same.
!
! Returns:
!   ans : `Polynomial3D_` - the product
!
! Examples
!
! - [test 1](|classes|Polynomial3D/examples/Multiplication_test_1.F90)
!
! See also: [[Polynomial3D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Multiplication_obj_Int32( obj1, obj2 ) &
  & RESULT( Ans )
  CLASS( Polynomial3D_ ), INTENT( IN ) :: obj1
  !! the polynomial
  INTEGER( Int32 ), INTENT( IN ) :: obj2
  !! the scalar
  TYPE( Polynomial3D_ ) :: ans
  !! the product
END FUNCTION func_Multiplication_obj_Int32
END INTERFACE

!----------------------------------------------------------------------------
!                                             Multiplication@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Multiplies a polynomial by an `Int64` scalar
!
! Returns the product `obj1 * obj2` as a new polynomial.
! The result multiplies each coefficient of `obj1` by `obj2`.
! The degrees and variable names stay the same.
!
! Returns:
!   ans : `Polynomial3D_` - the product
!
! Examples
!
! - [test 1](|classes|Polynomial3D/examples/Multiplication_test_1.F90)
!
! See also: [[Polynomial3D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Multiplication_obj_Int64( obj1, obj2 ) &
  & RESULT( Ans )
  CLASS( Polynomial3D_ ), INTENT( IN ) :: obj1
  !! the polynomial
  INTEGER( Int64 ), INTENT( IN ) :: obj2
  !! the scalar
  TYPE( Polynomial3D_ ) :: ans
  !! the product
END FUNCTION func_Multiplication_obj_Int64
END INTERFACE

!----------------------------------------------------------------------------
!                                             Multiplication@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Multiplies a polynomial by a `Real32` scalar
!
! Returns the product `obj1 * obj2` as a new polynomial.
! The result multiplies each coefficient of `obj1` by `obj2`.
! The degrees and variable names stay the same.
!
! Returns:
!   ans : `Polynomial3D_` - the product
!
! Examples
!
! - [test 1](|classes|Polynomial3D/examples/Multiplication_test_1.F90)
!
! See also: [[Polynomial3D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Multiplication_obj_Real32( obj1, obj2 ) &
  & RESULT( Ans )
  CLASS( Polynomial3D_ ), INTENT( IN ) :: obj1
  !! the polynomial
  REAL( Real32 ), INTENT( IN ) :: obj2
  !! the scalar
  TYPE( Polynomial3D_ ) :: ans
  !! the product
END FUNCTION func_Multiplication_obj_Real32
END INTERFACE

!----------------------------------------------------------------------------
!                                            Multiplication@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Multiplies a polynomial by a `Real64` scalar
!
! Returns the product `obj1 * obj2` as a new polynomial.
! The result multiplies each coefficient of `obj1` by `obj2`.
! The degrees and variable names stay the same.
!
! Returns:
!   ans : `Polynomial3D_` - the product
!
! Examples
!
! - [test 1](|classes|Polynomial3D/examples/Multiplication_test_1.F90)
!
! See also: [[Polynomial3D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Multiplication_obj_Real64( obj1, obj2 ) &
  & RESULT( Ans )
  CLASS( Polynomial3D_ ), INTENT( IN ) :: obj1
  !! the polynomial
  REAL( Real64 ), INTENT( IN ) :: obj2
  !! the scalar
  TYPE( Polynomial3D_ ) :: ans
  !! the product
END FUNCTION func_Multiplication_obj_Real64
END INTERFACE

!----------------------------------------------------------------------------
!                                             Multiplication@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Multiplies an `Int8` scalar by a polynomial
!
! Returns the product `obj1 * obj2` as a new polynomial.
! The result multiplies each coefficient of `obj2` by `obj1`.
! The degrees stay the same.
! The result takes the variable names of `obj2`.
!
! Returns:
!   ans : `Polynomial3D_` - the product
!
! Examples
!
! - [test 1](|classes|Polynomial3D/examples/Multiplication_test_1.F90)
!
! See also: [[Polynomial3D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Multiplication_Int8_obj( obj1, obj2 ) &
  & RESULT( Ans )
  INTEGER( Int8 ), INTENT( IN ) :: obj1
  !! the scalar
  CLASS( Polynomial3D_ ), INTENT( IN ) :: obj2
  !! the polynomial
  TYPE( Polynomial3D_ ) :: ans
  !! the product
END FUNCTION func_Multiplication_Int8_obj
END INTERFACE

!----------------------------------------------------------------------------
!                                             Multiplication@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Multiplies an `Int16` scalar by a polynomial
!
! Returns the product `obj1 * obj2` as a new polynomial.
! The result multiplies each coefficient of `obj2` by `obj1`.
! The degrees stay the same.
! The result takes the variable names of `obj2`.
!
! Returns:
!   ans : `Polynomial3D_` - the product
!
! Examples
!
! - [test 1](|classes|Polynomial3D/examples/Multiplication_test_1.F90)
!
! See also: [[Polynomial3D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Multiplication_Int16_obj( obj1, obj2 ) &
  & RESULT( Ans )
  INTEGER( Int16 ), INTENT( IN ) :: obj1
  !! the scalar
  CLASS( Polynomial3D_ ), INTENT( IN ) :: obj2
  !! the polynomial
  TYPE( Polynomial3D_ ) :: ans
  !! the product
END FUNCTION func_Multiplication_Int16_obj
END INTERFACE

!----------------------------------------------------------------------------
!                                             Multiplication@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Multiplies an `Int32` scalar by a polynomial
!
! Returns the product `obj1 * obj2` as a new polynomial.
! The result multiplies each coefficient of `obj2` by `obj1`.
! The degrees stay the same.
! The result takes the variable names of `obj2`.
!
! Returns:
!   ans : `Polynomial3D_` - the product
!
! Examples
!
! - [test 1](|classes|Polynomial3D/examples/Multiplication_test_1.F90)
!
! See also: [[Polynomial3D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Multiplication_Int32_obj( obj1, obj2 ) &
  & RESULT( Ans )
  INTEGER( Int32 ), INTENT( IN ) :: obj1
  !! the scalar
  CLASS( Polynomial3D_ ), INTENT( IN ) :: obj2
  !! the polynomial
  TYPE( Polynomial3D_ ) :: ans
  !! the product
END FUNCTION func_Multiplication_Int32_obj
END INTERFACE

!----------------------------------------------------------------------------
!                                             Multiplication@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Multiplies an `Int64` scalar by a polynomial
!
! Returns the product `obj1 * obj2` as a new polynomial.
! The result multiplies each coefficient of `obj2` by `obj1`.
! The degrees stay the same.
! The result takes the variable names of `obj2`.
!
! Returns:
!   ans : `Polynomial3D_` - the product
!
! Examples
!
! - [test 1](|classes|Polynomial3D/examples/Multiplication_test_1.F90)
!
! See also: [[Polynomial3D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Multiplication_Int64_obj( obj1, obj2 ) &
  & RESULT( Ans )
  INTEGER( Int64 ), INTENT( IN ) :: obj1
  !! the scalar
  CLASS( Polynomial3D_ ), INTENT( IN ) :: obj2
  !! the polynomial
  TYPE( Polynomial3D_ ) :: ans
  !! the product
END FUNCTION func_Multiplication_Int64_obj
END INTERFACE

!----------------------------------------------------------------------------
!                                             Multiplication@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Multiplies a `Real32` scalar by a polynomial
!
! Returns the product `obj1 * obj2` as a new polynomial.
! The result multiplies each coefficient of `obj2` by `obj1`.
! The degrees stay the same.
! The result takes the variable names of `obj2`.
!
! Returns:
!   ans : `Polynomial3D_` - the product
!
! Examples
!
! - [test 1](|classes|Polynomial3D/examples/Multiplication_test_1.F90)
!
! See also: [[Polynomial3D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Multiplication_Real32_obj( obj1, obj2 ) &
  & RESULT( Ans )
  REAL( Real32 ), INTENT( IN ) :: obj1
  !! the scalar
  CLASS( Polynomial3D_ ), INTENT( IN ) :: obj2
  !! the polynomial
  TYPE( Polynomial3D_ ) :: ans
  !! the product
END FUNCTION func_Multiplication_Real32_obj
END INTERFACE

!----------------------------------------------------------------------------
!                                             Multiplication@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Multiplies a `Real64` scalar by a polynomial
!
! Returns the product `obj1 * obj2` as a new polynomial.
! The result multiplies each coefficient of `obj2` by `obj1`.
! The degrees stay the same.
! The result takes the variable names of `obj2`.
!
! Returns:
!   ans : `Polynomial3D_` - the product
!
! Examples
!
! - [test 1](|classes|Polynomial3D/examples/Multiplication_test_1.F90)
!
! See also: [[Polynomial3D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Multiplication_Real64_obj( obj1, obj2 ) &
  & RESULT( Ans )
  REAL( Real64 ), INTENT( IN ) :: obj1
  !! the scalar
  CLASS( Polynomial3D_ ), INTENT( IN ) :: obj2
  !! the polynomial
  TYPE( Polynomial3D_ ) :: ans
  !! the product
END FUNCTION func_Multiplication_Real64_obj
END INTERFACE
