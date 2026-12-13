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
! summary: Subtracts a polynomial from a polynomial
!
! Returns the difference `obj1 - obj2` as a new polynomial.
! The result holds the terms of `obj1` and the terms of `obj2` with
! their coefficients negated.
! The result takes the variable names of `obj1`.
!
! @bug
! `Initiate` merges like terms when they are neighbours after its
! sort, and misses the others. The result can hold unmerged like terms.
! @endbug
!
! Returns:
!   ans : `Polynomial3D_` - the difference
!
! Examples
!
! - [test 1](|classes|Polynomial3D/examples/Subtract_test_1.F90)
!
! See also: [[Polynomial3D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Subtract_obj_obj( obj1, obj2 ) RESULT( ans )
  CLASS( Polynomial3D_ ), INTENT( IN ) :: obj1
  !! the polynomial to subtract from
  CLASS( Polynomial3D_ ), INTENT( IN ) :: obj2
  !! the polynomial to subtract
  TYPE( Polynomial3D_ ) :: ans
  !! the difference
END FUNCTION func_Subtract_obj_obj
END INTERFACE

!----------------------------------------------------------------------------
!                                                   Subtract@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-12
! summary: Subtracts a monomial from a polynomial
!
! Returns the difference `obj1 - obj2` as a new polynomial.
! The monomial `obj2` counts as one term with coefficient 1.
! The result holds the terms of `obj1` and the term `-obj2`.
! The result takes the variable names of `obj1`.
!
! @bug
! `Initiate` merges like terms when they are neighbours after its
! sort, and misses the others. The result can hold unmerged like terms.
! @endbug
!
! Returns:
!   ans : `Polynomial3D_` - the difference
!
! Examples
!
! - [test 1](|classes|Polynomial3D/examples/Subtract_test_1.F90)
!
! See also: [[Polynomial3D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Subtract_obj_mono( obj1, obj2 ) RESULT( ans )
  CLASS( Polynomial3D_ ), INTENT( IN ) :: obj1
  !! the polynomial
  CLASS( Monomial3D_ ), INTENT( IN ) :: obj2
  !! the monomial to subtract
  TYPE( Polynomial3D_ ) :: ans
  !! the difference
END FUNCTION func_Subtract_obj_mono
END INTERFACE

!----------------------------------------------------------------------------
!                                                   Subtract@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-12
! summary: Subtracts a polynomial from a monomial
!
! Returns the difference `obj1 - obj2` as a new polynomial.
! The monomial `obj1` counts as one term with coefficient 1.
! The result holds the terms of `obj2` with their coefficients negated,
! and the term `obj1`.
! The result takes the variable names of `obj1`.
!
! @bug
! `Initiate` merges like terms when they are neighbours after its
! sort, and misses the others. The result can hold unmerged like terms.
! @endbug
!
! Returns:
!   ans : `Polynomial3D_` - the difference
!
! Examples
!
! - [test 1](|classes|Polynomial3D/examples/Subtract_test_1.F90)
!
! See also: [[Polynomial3D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Subtract_mono_obj( obj1, obj2 ) RESULT( ans )
  CLASS( Monomial3D_ ), INTENT( IN ) :: obj1
  !! the monomial
  CLASS( Polynomial3D_ ), INTENT( IN ) :: obj2
  !! the polynomial to subtract
  TYPE( Polynomial3D_ ) :: ans
  !! the difference
END FUNCTION func_Subtract_mono_obj
END INTERFACE

!----------------------------------------------------------------------------
!                                                   Subtract@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-12
! summary: Subtracts a monomial from a monomial
!
! Returns the difference `obj1 - obj2` as a new polynomial.
! Each monomial counts as one term with coefficient 1.
! The result has the term `obj1` and the term `-obj2`.
! The result takes the variable names of `obj1`.
!
! Returns:
!   ans : `Polynomial3D_` - the difference
!
! Examples
!
! - [test 1](|classes|Polynomial3D/examples/Subtract_test_1.F90)
!
! See also: [[Polynomial3D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Subtract_mono_mono( obj1, obj2 ) RESULT( ans )
  CLASS( Monomial3D_ ), INTENT( IN ) :: obj1
  !! the monomial to subtract from
  CLASS( Monomial3D_ ), INTENT( IN ) :: obj2
  !! the monomial to subtract
  TYPE( Polynomial3D_ ) :: ans
  !! the difference
END FUNCTION func_Subtract_mono_mono
END INTERFACE

!----------------------------------------------------------------------------
!                                                   Subtract@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-12
! summary: Subtracts an `Int8` scalar from a monomial
!
! Returns the difference `obj1 - obj2` as a new polynomial.
! The polynomial has two terms: the constant `-obj2` and the monomial
! `obj1` with coefficient 1.
! The result takes the variable names of `obj1`.
!
! Returns:
!   ans : `Polynomial3D_` - the difference
!
! Examples
!
! - [test 1](|classes|Polynomial3D/examples/Subtract_test_1.F90)
!
! See also: [[Polynomial3D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Subtract_mono_Int8( obj1, obj2 ) RESULT( ans )
  CLASS( Monomial3D_ ), INTENT( IN ) :: obj1
  !! the monomial
  INTEGER( Int8 ), INTENT( IN ) :: obj2
  !! the constant to subtract
  TYPE( Polynomial3D_ ) :: ans
  !! the difference
END FUNCTION func_Subtract_mono_Int8
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-12
! summary: Subtracts an `Int16` scalar from a monomial
!
! Returns the difference `obj1 - obj2` as a new polynomial.
! The polynomial has two terms: the constant `-obj2` and the monomial
! `obj1` with coefficient 1.
! The result takes the variable names of `obj1`.
!
! Returns:
!   ans : `Polynomial3D_` - the difference
!
! Examples
!
! - [test 1](|classes|Polynomial3D/examples/Subtract_test_1.F90)
!
! See also: [[Polynomial3D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Subtract_mono_Int16( obj1, obj2 ) RESULT( ans )
  CLASS( Monomial3D_ ), INTENT( IN ) :: obj1
  !! the monomial
  INTEGER( Int16 ), INTENT( IN ) :: obj2
  !! the constant to subtract
  TYPE( Polynomial3D_ ) :: ans
  !! the difference
END FUNCTION func_Subtract_mono_Int16
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-12
! summary: Subtracts an `Int32` scalar from a monomial
!
! Returns the difference `obj1 - obj2` as a new polynomial.
! The polynomial has two terms: the constant `-obj2` and the monomial
! `obj1` with coefficient 1.
! The result takes the variable names of `obj1`.
!
! Returns:
!   ans : `Polynomial3D_` - the difference
!
! Examples
!
! - [test 1](|classes|Polynomial3D/examples/Subtract_test_1.F90)
!
! See also: [[Polynomial3D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Subtract_mono_Int32( obj1, obj2 ) RESULT( ans )
  CLASS( Monomial3D_ ), INTENT( IN ) :: obj1
  !! the monomial
  INTEGER( Int32 ), INTENT( IN ) :: obj2
  !! the constant to subtract
  TYPE( Polynomial3D_ ) :: ans
  !! the difference
END FUNCTION func_Subtract_mono_Int32
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-12
! summary: Subtracts an `Int64` scalar from a monomial
!
! Returns the difference `obj1 - obj2` as a new polynomial.
! The polynomial has two terms: the constant `-obj2` and the monomial
! `obj1` with coefficient 1.
! The result takes the variable names of `obj1`.
!
! Returns:
!   ans : `Polynomial3D_` - the difference
!
! Examples
!
! - [test 1](|classes|Polynomial3D/examples/Subtract_test_1.F90)
!
! See also: [[Polynomial3D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Subtract_mono_Int64( obj1, obj2 ) RESULT( ans )
  CLASS( Monomial3D_ ), INTENT( IN ) :: obj1
  !! the monomial
  INTEGER( Int64 ), INTENT( IN ) :: obj2
  !! the constant to subtract
  TYPE( Polynomial3D_ ) :: ans
  !! the difference
END FUNCTION func_Subtract_mono_Int64
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-12
! summary: Subtracts a `Real32` scalar from a monomial
!
! Returns the difference `obj1 - obj2` as a new polynomial.
! The polynomial has two terms: the constant `-obj2` and the monomial
! `obj1` with coefficient 1.
! The result takes the variable names of `obj1`.
!
! Returns:
!   ans : `Polynomial3D_` - the difference
!
! Examples
!
! - [test 1](|classes|Polynomial3D/examples/Subtract_test_1.F90)
!
! See also: [[Polynomial3D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Subtract_mono_Real32( obj1, obj2 ) &
  & RESULT( ans )
  CLASS( Monomial3D_ ), INTENT( IN ) :: obj1
  !! the monomial
  REAL( Real32 ), INTENT( IN ) :: obj2
  !! the constant to subtract
  TYPE( Polynomial3D_ ) :: ans
  !! the difference
END FUNCTION func_Subtract_mono_Real32
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-12
! summary: Subtracts a `Real64` scalar from a monomial
!
! Returns the difference `obj1 - obj2` as a new polynomial.
! The polynomial has two terms: the constant `-obj2` and the monomial
! `obj1` with coefficient 1.
! The result takes the variable names of `obj1`.
!
! Returns:
!   ans : `Polynomial3D_` - the difference
!
! Examples
!
! - [test 1](|classes|Polynomial3D/examples/Subtract_test_1.F90)
!
! See also: [[Polynomial3D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Subtract_mono_Real64( obj1, obj2 ) &
  & RESULT( ans )
  CLASS( Monomial3D_ ), INTENT( IN ) :: obj1
  !! the monomial
  REAL( Real64 ), INTENT( IN ) :: obj2
  !! the constant to subtract
  TYPE( Polynomial3D_ ) :: ans
  !! the difference
END FUNCTION func_Subtract_mono_Real64
END INTERFACE

!----------------------------------------------------------------------------
!                                                  Subtract@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Subtracts a monomial from an `Int8` scalar
!
! Returns the difference `obj1 - obj2` as a new polynomial.
! The polynomial has two terms: the constant `obj1` and the monomial
! `obj2` with coefficient -1.
! The result takes the variable names of `obj2`.
!
! Returns:
!   ans : `Polynomial3D_` - the difference
!
! Examples
!
! - [test 1](|classes|Polynomial3D/examples/Subtract_test_1.F90)
!
! See also: [[Polynomial3D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Subtract_Int8_mono( obj1, obj2 ) RESULT( ans )
  INTEGER( Int8 ), INTENT( IN ) :: obj1
  !! the constant to subtract from
  CLASS( Monomial3D_ ), INTENT( IN ) :: obj2
  !! the monomial to subtract
  TYPE( Polynomial3D_ ) :: ans
  !! the difference
END FUNCTION func_Subtract_Int8_mono
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Subtracts a monomial from an `Int16` scalar
!
! Returns the difference `obj1 - obj2` as a new polynomial.
! The polynomial has two terms: the constant `obj1` and the monomial
! `obj2` with coefficient -1.
! The result takes the variable names of `obj2`.
!
! Returns:
!   ans : `Polynomial3D_` - the difference
!
! Examples
!
! - [test 1](|classes|Polynomial3D/examples/Subtract_test_1.F90)
!
! See also: [[Polynomial3D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Subtract_Int16_mono( obj1, obj2 ) RESULT( ans )
  INTEGER( Int16 ), INTENT( IN ) :: obj1
  !! the constant to subtract from
  CLASS( Monomial3D_ ), INTENT( IN ) :: obj2
  !! the monomial to subtract
  TYPE( Polynomial3D_ ) :: ans
  !! the difference
END FUNCTION func_Subtract_Int16_mono
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Subtracts a monomial from an `Int32` scalar
!
! Returns the difference `obj1 - obj2` as a new polynomial.
! The polynomial has two terms: the constant `obj1` and the monomial
! `obj2` with coefficient -1.
! The result takes the variable names of `obj2`.
!
! Returns:
!   ans : `Polynomial3D_` - the difference
!
! Examples
!
! - [test 1](|classes|Polynomial3D/examples/Subtract_test_1.F90)
!
! See also: [[Polynomial3D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Subtract_Int32_mono( obj1, obj2 ) RESULT( ans )
  INTEGER( Int32 ), INTENT( IN ) :: obj1
  !! the constant to subtract from
  CLASS( Monomial3D_ ), INTENT( IN ) :: obj2
  !! the monomial to subtract
  TYPE( Polynomial3D_ ) :: ans
  !! the difference
END FUNCTION func_Subtract_Int32_mono
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Subtracts a monomial from an `Int64` scalar
!
! Returns the difference `obj1 - obj2` as a new polynomial.
! The polynomial has two terms: the constant `obj1` and the monomial
! `obj2` with coefficient -1.
! The result takes the variable names of `obj2`.
!
! Returns:
!   ans : `Polynomial3D_` - the difference
!
! Examples
!
! - [test 1](|classes|Polynomial3D/examples/Subtract_test_1.F90)
!
! See also: [[Polynomial3D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Subtract_Int64_mono( obj1, obj2 ) RESULT( ans )
  INTEGER( Int64 ), INTENT( IN ) :: obj1
  !! the constant to subtract from
  CLASS( Monomial3D_ ), INTENT( IN ) :: obj2
  !! the monomial to subtract
  TYPE( Polynomial3D_ ) :: ans
  !! the difference
END FUNCTION func_Subtract_Int64_mono
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Subtracts a monomial from a `Real32` scalar
!
! Returns the difference `obj1 - obj2` as a new polynomial.
! The polynomial has two terms: the constant `obj1` and the monomial
! `obj2` with coefficient -1.
! The result takes the variable names of `obj2`.
!
! Returns:
!   ans : `Polynomial3D_` - the difference
!
! Examples
!
! - [test 1](|classes|Polynomial3D/examples/Subtract_test_1.F90)
!
! See also: [[Polynomial3D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Subtract_Real32_mono( obj1, obj2 ) &
  & RESULT( ans )
  REAL( Real32 ), INTENT( IN ) :: obj1
  !! the constant to subtract from
  CLASS( Monomial3D_ ), INTENT( IN ) :: obj2
  !! the monomial to subtract
  TYPE( Polynomial3D_ ) :: ans
  !! the difference
END FUNCTION func_Subtract_Real32_mono
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Subtracts a monomial from a `Real64` scalar
!
! Returns the difference `obj1 - obj2` as a new polynomial.
! The polynomial has two terms: the constant `obj1` and the monomial
! `obj2` with coefficient -1.
! The result takes the variable names of `obj2`.
!
! Returns:
!   ans : `Polynomial3D_` - the difference
!
! Examples
!
! - [test 1](|classes|Polynomial3D/examples/Subtract_test_1.F90)
!
! See also: [[Polynomial3D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Subtract_Real64_mono( obj1, obj2 )  &
  & RESULT( ans )
  REAL( Real64 ), INTENT( IN ) :: obj1
  !! the constant to subtract from
  CLASS( Monomial3D_ ), INTENT( IN ) :: obj2
  !! the monomial to subtract
  TYPE( Polynomial3D_ ) :: ans
  !! the difference
END FUNCTION func_Subtract_Real64_mono
END INTERFACE

!----------------------------------------------------------------------------
!                                                   Subtract@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Subtracts an `Int8` scalar from a polynomial
!
! Returns the difference `obj1 - obj2` as a new polynomial.
! The result holds the terms of `obj1` and the constant term `-obj2`.
! The result takes the variable names of `obj1`.
!
! @bug
! `Initiate` merges like terms when they are neighbours after its
! sort, and misses the others. The result can hold unmerged like terms.
! @endbug
!
! Returns:
!   ans : `Polynomial3D_` - the difference
!
! Examples
!
! - [test 1](|classes|Polynomial3D/examples/Subtract_test_1.F90)
!
! See also: [[Polynomial3D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Subtract_obj_Int8( obj1, obj2 ) RESULT( Ans )
  CLASS( Polynomial3D_ ), INTENT( IN ) :: obj1
  !! the polynomial
  INTEGER( Int8 ), INTENT( IN ) :: obj2
  !! the constant to subtract
  TYPE( Polynomial3D_ ) :: ans
  !! the difference
END FUNCTION func_Subtract_obj_Int8
END INTERFACE

!----------------------------------------------------------------------------
!                                                  Subtract@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Subtracts an `Int16` scalar from a polynomial
!
! Returns the difference `obj1 - obj2` as a new polynomial.
! The result holds the terms of `obj1` and the constant term `-obj2`.
! The result takes the variable names of `obj1`.
!
! @bug
! `Initiate` merges like terms when they are neighbours after its
! sort, and misses the others. The result can hold unmerged like terms.
! @endbug
!
! Returns:
!   ans : `Polynomial3D_` - the difference
!
! Examples
!
! - [test 1](|classes|Polynomial3D/examples/Subtract_test_1.F90)
!
! See also: [[Polynomial3D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Subtract_obj_Int16( obj1, obj2 ) RESULT( Ans )
  CLASS( Polynomial3D_ ), INTENT( IN ) :: obj1
  !! the polynomial
  INTEGER( Int16 ), INTENT( IN ) :: obj2
  !! the constant to subtract
  TYPE( Polynomial3D_ ) :: ans
  !! the difference
END FUNCTION func_Subtract_obj_Int16
END INTERFACE

!----------------------------------------------------------------------------
!                                                   Subtract@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Subtracts an `Int32` scalar from a polynomial
!
! Returns the difference `obj1 - obj2` as a new polynomial.
! The result holds the terms of `obj1` and the constant term `-obj2`.
! The result takes the variable names of `obj1`.
!
! @bug
! `Initiate` merges like terms when they are neighbours after its
! sort, and misses the others. The result can hold unmerged like terms.
! @endbug
!
! Returns:
!   ans : `Polynomial3D_` - the difference
!
! Examples
!
! - [test 1](|classes|Polynomial3D/examples/Subtract_test_1.F90)
!
! See also: [[Polynomial3D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Subtract_obj_Int32( obj1, obj2 ) RESULT( Ans )
  CLASS( Polynomial3D_ ), INTENT( IN ) :: obj1
  !! the polynomial
  INTEGER( Int32 ), INTENT( IN ) :: obj2
  !! the constant to subtract
  TYPE( Polynomial3D_ ) :: ans
  !! the difference
END FUNCTION func_Subtract_obj_Int32
END INTERFACE

!----------------------------------------------------------------------------
!                                                   Subtract@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Subtracts an `Int64` scalar from a polynomial
!
! Returns the difference `obj1 - obj2` as a new polynomial.
! The result holds the terms of `obj1` and the constant term `-obj2`.
! The result takes the variable names of `obj1`.
!
! @bug
! `Initiate` merges like terms when they are neighbours after its
! sort, and misses the others. The result can hold unmerged like terms.
! @endbug
!
! Returns:
!   ans : `Polynomial3D_` - the difference
!
! Examples
!
! - [test 1](|classes|Polynomial3D/examples/Subtract_test_1.F90)
!
! See also: [[Polynomial3D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Subtract_obj_Int64( obj1, obj2 ) RESULT( Ans )
  CLASS( Polynomial3D_ ), INTENT( IN ) :: obj1
  !! the polynomial
  INTEGER( Int64 ), INTENT( IN ) :: obj2
  !! the constant to subtract
  TYPE( Polynomial3D_ ) :: ans
  !! the difference
END FUNCTION func_Subtract_obj_Int64
END INTERFACE

!----------------------------------------------------------------------------
!                                                   Subtract@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Subtracts a `Real32` scalar from a polynomial
!
! Returns the difference `obj1 - obj2` as a new polynomial.
! The result holds the terms of `obj1` and the constant term `-obj2`.
! The result takes the variable names of `obj1`.
!
! @bug
! `Initiate` merges like terms when they are neighbours after its
! sort, and misses the others. The result can hold unmerged like terms.
! @endbug
!
! Returns:
!   ans : `Polynomial3D_` - the difference
!
! Examples
!
! - [test 1](|classes|Polynomial3D/examples/Subtract_test_1.F90)
!
! See also: [[Polynomial3D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Subtract_obj_Real32( obj1, obj2 ) RESULT( Ans )
  CLASS( Polynomial3D_ ), INTENT( IN ) :: obj1
  !! the polynomial
  REAL( Real32 ), INTENT( IN ) :: obj2
  !! the constant to subtract
  TYPE( Polynomial3D_ ) :: ans
  !! the difference
END FUNCTION func_Subtract_obj_Real32
END INTERFACE

!----------------------------------------------------------------------------
!                                                   Subtract@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Subtracts a `Real64` scalar from a polynomial
!
! Returns the difference `obj1 - obj2` as a new polynomial.
! The result holds the terms of `obj1` and the constant term `-obj2`.
! The result takes the variable names of `obj1`.
!
! @bug
! `Initiate` merges like terms when they are neighbours after its
! sort, and misses the others. The result can hold unmerged like terms.
! @endbug
!
! Returns:
!   ans : `Polynomial3D_` - the difference
!
! Examples
!
! - [test 1](|classes|Polynomial3D/examples/Subtract_test_1.F90)
!
! See also: [[Polynomial3D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Subtract_obj_Real64( obj1, obj2 ) RESULT( Ans )
  CLASS( Polynomial3D_ ), INTENT( IN ) :: obj1
  !! the polynomial
  REAL( Real64 ), INTENT( IN ) :: obj2
  !! the constant to subtract
  TYPE( Polynomial3D_ ) :: ans
  !! the difference
END FUNCTION func_Subtract_obj_Real64
END INTERFACE

!----------------------------------------------------------------------------
!                                                   Subtract@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Subtracts a polynomial from an `Int8` scalar
!
! Returns the difference `obj1 - obj2` as a new polynomial.
! The result holds the terms of `obj2` with their coefficients negated.
! It also holds the constant term `obj1`.
! The result takes the variable names of `obj2`.
!
! @bug
! `Initiate` merges like terms when they are neighbours after its
! sort, and misses the others. The result can hold unmerged like terms.
! @endbug
!
! Returns:
!   ans : `Polynomial3D_` - the difference
!
! Examples
!
! - [test 1](|classes|Polynomial3D/examples/Subtract_test_1.F90)
!
! See also: [[Polynomial3D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Subtract_Int8_obj( obj1, obj2 ) RESULT( Ans )
  INTEGER( Int8 ), INTENT( IN ) :: obj1
  !! the constant to subtract from
  CLASS( Polynomial3D_ ), INTENT( IN ) :: obj2
  !! the polynomial to subtract
  TYPE( Polynomial3D_ ) :: ans
  !! the difference
END FUNCTION func_Subtract_Int8_obj
END INTERFACE

!----------------------------------------------------------------------------
!                                                   Subtract@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Subtracts a polynomial from an `Int16` scalar
!
! Returns the difference `obj1 - obj2` as a new polynomial.
! The result holds the terms of `obj2` with their coefficients negated.
! It also holds the constant term `obj1`.
! The result takes the variable names of `obj2`.
!
! @bug
! `Initiate` merges like terms when they are neighbours after its
! sort, and misses the others. The result can hold unmerged like terms.
! @endbug
!
! Returns:
!   ans : `Polynomial3D_` - the difference
!
! Examples
!
! - [test 1](|classes|Polynomial3D/examples/Subtract_test_1.F90)
!
! See also: [[Polynomial3D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Subtract_Int16_obj( obj1, obj2 ) RESULT( Ans )
  INTEGER( Int16 ), INTENT( IN ) :: obj1
  !! the constant to subtract from
  CLASS( Polynomial3D_ ), INTENT( IN ) :: obj2
  !! the polynomial to subtract
  TYPE( Polynomial3D_ ) :: ans
  !! the difference
END FUNCTION func_Subtract_Int16_obj
END INTERFACE

!----------------------------------------------------------------------------
!                                                   Subtract@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Subtracts a polynomial from an `Int32` scalar
!
! Returns the difference `obj1 - obj2` as a new polynomial.
! The result holds the terms of `obj2` with their coefficients negated.
! It also holds the constant term `obj1`.
! The result takes the variable names of `obj2`.
!
! @bug
! `Initiate` merges like terms when they are neighbours after its
! sort, and misses the others. The result can hold unmerged like terms.
! @endbug
!
! Returns:
!   ans : `Polynomial3D_` - the difference
!
! Examples
!
! - [test 1](|classes|Polynomial3D/examples/Subtract_test_1.F90)
!
! See also: [[Polynomial3D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Subtract_Int32_obj( obj1, obj2 ) RESULT( Ans )
  INTEGER( Int32 ), INTENT( IN ) :: obj1
  !! the constant to subtract from
  CLASS( Polynomial3D_ ), INTENT( IN ) :: obj2
  !! the polynomial to subtract
  TYPE( Polynomial3D_ ) :: ans
  !! the difference
END FUNCTION func_Subtract_Int32_obj
END INTERFACE

!----------------------------------------------------------------------------
!                                                   Subtract@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Subtracts a polynomial from an `Int64` scalar
!
! Returns the difference `obj1 - obj2` as a new polynomial.
! The result holds the terms of `obj2` with their coefficients negated.
! It also holds the constant term `obj1`.
! The result takes the variable names of `obj2`.
!
! @bug
! `Initiate` merges like terms when they are neighbours after its
! sort, and misses the others. The result can hold unmerged like terms.
! @endbug
!
! Returns:
!   ans : `Polynomial3D_` - the difference
!
! Examples
!
! - [test 1](|classes|Polynomial3D/examples/Subtract_test_1.F90)
!
! See also: [[Polynomial3D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Subtract_Int64_obj( obj1, obj2 ) RESULT( Ans )
  INTEGER( Int64 ), INTENT( IN ) :: obj1
  !! the constant to subtract from
  CLASS( Polynomial3D_ ), INTENT( IN ) :: obj2
  !! the polynomial to subtract
  TYPE( Polynomial3D_ ) :: ans
  !! the difference
END FUNCTION func_Subtract_Int64_obj
END INTERFACE

!----------------------------------------------------------------------------
!                                                   Subtract@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Subtracts a polynomial from a `Real32` scalar
!
! Returns the difference `obj1 - obj2` as a new polynomial.
! The result holds the terms of `obj2` with their coefficients negated.
! It also holds the constant term `obj1`.
! The result takes the variable names of `obj2`.
!
! @bug
! `Initiate` merges like terms when they are neighbours after its
! sort, and misses the others. The result can hold unmerged like terms.
! @endbug
!
! Returns:
!   ans : `Polynomial3D_` - the difference
!
! Examples
!
! - [test 1](|classes|Polynomial3D/examples/Subtract_test_1.F90)
!
! See also: [[Polynomial3D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Subtract_Real32_obj( obj1, obj2 )  &
  & RESULT( Ans )
  REAL( Real32 ), INTENT( IN ) :: obj1
  !! the constant to subtract from
  CLASS( Polynomial3D_ ), INTENT( IN ) :: obj2
  !! the polynomial to subtract
  TYPE( Polynomial3D_ ) :: ans
  !! the difference
END FUNCTION func_Subtract_Real32_obj
END INTERFACE

!----------------------------------------------------------------------------
!                                                   Subtract@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Subtracts a polynomial from a `Real64` scalar
!
! Returns the difference `obj1 - obj2` as a new polynomial.
! The result holds the terms of `obj2` with their coefficients negated.
! It also holds the constant term `obj1`.
! The result takes the variable names of `obj2`.
!
! @bug
! `Initiate` merges like terms when they are neighbours after its
! sort, and misses the others. The result can hold unmerged like terms.
! @endbug
!
! Returns:
!   ans : `Polynomial3D_` - the difference
!
! Examples
!
! - [test 1](|classes|Polynomial3D/examples/Subtract_test_1.F90)
!
! See also: [[Polynomial3D_:Initiate]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Subtract_Real64_obj( obj1, obj2 ) &
  & RESULT( Ans )
  REAL( Real64 ), INTENT( IN ) :: obj1
  !! the constant to subtract from
  CLASS( Polynomial3D_ ), INTENT( IN ) :: obj2
  !! the polynomial to subtract
  TYPE( Polynomial3D_ ) :: ans
  !! the difference
END FUNCTION func_Subtract_Real64_obj
END INTERFACE
