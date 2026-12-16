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
!                                             Multiplication@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Multiplies a polynomial by a monomial, returns a polynomial
!
! Use it as `obj1 * obj2`.
! The monomial counts with coefficient 1.
! Each term of `obj1` keeps its coefficient.
! Its degree grows by the degree of `obj2`.
! The variable name comes from `obj2`.
!
! Returns:
!   ans : `Polynomial1D_` - the product
!
! Examples
!
! - [test 1](|classes|Polynomial1D/examples/Multiplication_test_1.F90)
!
! See also: [[func_Multiplication_mono_obj]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Multiplication_obj_mono( obj1, obj2 ) &
  & RESULT( ans )
  CLASS( Polynomial1D_ ), INTENT( IN ) :: obj1
  !! the polynomial
  CLASS( Monomial1D_ ), INTENT( IN ) :: obj2
  !! the monomial
  TYPE( Polynomial1D_ ) :: ans
  !! the product
END FUNCTION func_Multiplication_obj_mono
END INTERFACE

!----------------------------------------------------------------------------
!                                             Multiplication@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Multiplies a monomial by a polynomial, returns a polynomial
!
! Use it as `obj1 * obj2`.
! The monomial counts with coefficient 1.
! Each term of `obj2` keeps its coefficient.
! Its degree grows by the degree of `obj1`.
! The variable name comes from `obj1`.
!
! Returns:
!   ans : `Polynomial1D_` - the product
!
! Examples
!
! - [test 1](|classes|Polynomial1D/examples/Multiplication_test_1.F90)
!
! See also: [[func_Multiplication_obj_mono]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Multiplication_mono_obj( obj1, obj2 ) &
  & RESULT( ans )
  CLASS( Monomial1D_ ), INTENT( IN ) :: obj1
  !! the monomial
  CLASS( Polynomial1D_ ), INTENT( IN ) :: obj2
  !! the polynomial
  TYPE( Polynomial1D_ ) :: ans
  !! the product
END FUNCTION func_Multiplication_mono_obj
END INTERFACE

!----------------------------------------------------------------------------
!                                             Multiplication@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Multiplies two polynomials, returns a polynomial
!
! Use it as `obj1 * obj2`.
! Each term of `obj1` multiplies each term of `obj2`.
! The coefficients multiply and the degrees add.
! The variable name comes from `obj1`.
!
! If an operand has no terms, the result is the zero polynomial.
! If `obj1` has no terms, the variable name comes from `obj2`.
!
! Changes:
!   - 2026-12-16: The operands can be empty polynomials
!
! Returns:
!   ans : `Polynomial1D_` - the product
!
! Examples
!
! - [test 1](|classes|Polynomial1D/examples/Multiplication_test_1.F90)
! - [test 2](|classes|Polynomial1D/examples/Multiplication_test_2.F90)
!
! See also: [[func_Multiplication_obj_mono]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Multiplication_obj_obj( obj1, obj2 ) &
  & RESULT( ans )
  CLASS( Polynomial1D_ ), INTENT( IN ) :: obj1
  !! the first polynomial
  CLASS( Polynomial1D_ ), INTENT( IN ) :: obj2
  !! the second polynomial
  TYPE( Polynomial1D_ ) :: ans
  !! the product
END FUNCTION func_Multiplication_obj_obj
END INTERFACE

!----------------------------------------------------------------------------
!                                             Multiplication@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Multiplies a polynomial by an 8-bit integer
!
! Use it as `obj1 * obj2`.
! The code converts `obj2` to `REAL(DFP)` and multiplies each
! coefficient of `obj1` by it.
! The degrees and the variable name do not change.
! If `obj1` has no terms, the result is the zero polynomial.
!
! Changes:
!   - 2026-12-16: `obj1` can be an empty polynomial
!
! Returns:
!   ans : `Polynomial1D_` - the scaled polynomial
!
! Examples
!
! - [test 1](|classes|Polynomial1D/examples/Multiplication_test_1.F90)
! - [test 2](|classes|Polynomial1D/examples/Multiplication_test_2.F90)
!
! See also: [[func_Multiplication_obj_obj]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Multiplication_obj_Int8( obj1, obj2 ) RESULT( ans )
  CLASS( Polynomial1D_ ), INTENT( IN ) :: obj1
  !! the polynomial
  INTEGER( Int8 ), INTENT( IN ) :: obj2
  !! the scalar factor
  TYPE( Polynomial1D_ ) :: ans
  !! the product
END FUNCTION func_Multiplication_obj_Int8
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Multiplies a polynomial by a 16-bit integer
!
! Use it as `obj1 * obj2`.
! The code converts `obj2` to `REAL(DFP)` and multiplies each
! coefficient of `obj1` by it.
! The degrees and the variable name do not change.
!
! Returns:
!   ans : `Polynomial1D_` - the scaled polynomial
!
! Examples
!
! - [test 1](|classes|Polynomial1D/examples/Multiplication_test_1.F90)
!
! See also: [[func_Multiplication_obj_Int8]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Multiplication_obj_Int16( obj1, obj2 ) RESULT( ans )
  CLASS( Polynomial1D_ ), INTENT( IN ) :: obj1
  !! the polynomial
  INTEGER( Int16 ), INTENT( IN ) :: obj2
  !! the scalar factor
  TYPE( Polynomial1D_ ) :: ans
  !! the product
END FUNCTION func_Multiplication_obj_Int16
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Multiplies a polynomial by a 32-bit integer
!
! Use it as `obj1 * obj2`.
! The code converts `obj2` to `REAL(DFP)` and multiplies each
! coefficient of `obj1` by it.
! The degrees and the variable name do not change.
!
! Returns:
!   ans : `Polynomial1D_` - the scaled polynomial
!
! Examples
!
! - [test 1](|classes|Polynomial1D/examples/Multiplication_test_1.F90)
!
! See also: [[func_Multiplication_obj_Int8]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Multiplication_obj_Int32( obj1, obj2 ) RESULT( ans )
  CLASS( Polynomial1D_ ), INTENT( IN ) :: obj1
  !! the polynomial
  INTEGER( Int32 ), INTENT( IN ) :: obj2
  !! the scalar factor
  TYPE( Polynomial1D_ ) :: ans
  !! the product
END FUNCTION func_Multiplication_obj_Int32
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Multiplies a polynomial by a 64-bit integer
!
! Use it as `obj1 * obj2`.
! The code converts `obj2` to `REAL(DFP)` and multiplies each
! coefficient of `obj1` by it.
! The degrees and the variable name do not change.
!
! Returns:
!   ans : `Polynomial1D_` - the scaled polynomial
!
! Examples
!
! - [test 1](|classes|Polynomial1D/examples/Multiplication_test_1.F90)
!
! See also: [[func_Multiplication_obj_Int8]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Multiplication_obj_Int64( obj1, obj2 ) RESULT( ans )
  CLASS( Polynomial1D_ ), INTENT( IN ) :: obj1
  !! the polynomial
  INTEGER( Int64 ), INTENT( IN ) :: obj2
  !! the scalar factor
  TYPE( Polynomial1D_ ) :: ans
  !! the product
END FUNCTION func_Multiplication_obj_Int64
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Multiplies a polynomial by a 32-bit real number
!
! Use it as `obj1 * obj2`.
! The code converts `obj2` to `REAL(DFP)` and multiplies each
! coefficient of `obj1` by it.
! The degrees and the variable name do not change.
!
! Returns:
!   ans : `Polynomial1D_` - the scaled polynomial
!
! Examples
!
! - [test 1](|classes|Polynomial1D/examples/Multiplication_test_1.F90)
!
! See also: [[func_Multiplication_obj_Int8]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Multiplication_obj_Real32( obj1, obj2 ) &
  & RESULT( ans )
  CLASS( Polynomial1D_ ), INTENT( IN ) :: obj1
  !! the polynomial
  REAL( Real32 ), INTENT( IN ) :: obj2
  !! the scalar factor
  TYPE( Polynomial1D_ ) :: ans
  !! the product
END FUNCTION func_Multiplication_obj_Real32
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Multiplies a polynomial by a 64-bit real number
!
! Use it as `obj1 * obj2`.
! The code converts `obj2` to `REAL(DFP)` and multiplies each
! coefficient of `obj1` by it.
! The degrees and the variable name do not change.
!
! Returns:
!   ans : `Polynomial1D_` - the scaled polynomial
!
! Examples
!
! - [test 1](|classes|Polynomial1D/examples/Multiplication_test_1.F90)
!
! See also: [[func_Multiplication_obj_Int8]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Multiplication_obj_Real64( obj1, obj2 )  &
  & RESULT( ans )
  CLASS( Polynomial1D_ ), INTENT( IN ) :: obj1
  !! the polynomial
  REAL( Real64 ), INTENT( IN ) :: obj2
  !! the scalar factor
  TYPE( Polynomial1D_ ) :: ans
  !! the product
END FUNCTION func_Multiplication_obj_Real64
END INTERFACE

!----------------------------------------------------------------------------
!                                            Multiplication@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Multiplies an 8-bit integer by a polynomial
!
! Use it as `obj1 * obj2`.
! The code converts `obj1` to `REAL(DFP)` and multiplies each
! coefficient of `obj2` by it.
! The degrees and the variable name do not change.
! If `obj2` has no terms, the result is the zero polynomial.
!
! Changes:
!   - 2026-12-16: `obj2` can be an empty polynomial
!
! Returns:
!   ans : `Polynomial1D_` - the scaled polynomial
!
! Examples
!
! - [test 1](|classes|Polynomial1D/examples/Multiplication_test_1.F90)
! - [test 2](|classes|Polynomial1D/examples/Multiplication_test_2.F90)
!
! See also: [[func_Multiplication_obj_Int8]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Multiplication_Int8_obj( obj1, obj2 ) RESULT( ans )
  INTEGER( Int8 ), INTENT( IN ) :: obj1
  !! the scalar factor
  CLASS( Polynomial1D_ ), INTENT( IN ) :: obj2
  !! the polynomial
  TYPE( Polynomial1D_ ) :: ans
  !! the product
END FUNCTION func_Multiplication_Int8_obj
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Multiplies a 16-bit integer by a polynomial
!
! Use it as `obj1 * obj2`.
! The code converts `obj1` to `REAL(DFP)` and multiplies each
! coefficient of `obj2` by it.
! The degrees and the variable name do not change.
!
! Returns:
!   ans : `Polynomial1D_` - the scaled polynomial
!
! Examples
!
! - [test 1](|classes|Polynomial1D/examples/Multiplication_test_1.F90)
!
! See also: [[func_Multiplication_Int8_obj]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Multiplication_Int16_obj( obj1, obj2 ) RESULT( ans )
  INTEGER( Int16 ), INTENT( IN ) :: obj1
  !! the scalar factor
  CLASS( Polynomial1D_ ), INTENT( IN ) :: obj2
  !! the polynomial
  TYPE( Polynomial1D_ ) :: ans
  !! the product
END FUNCTION func_Multiplication_Int16_obj
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Multiplies a 32-bit integer by a polynomial
!
! Use it as `obj1 * obj2`.
! The code converts `obj1` to `REAL(DFP)` and multiplies each
! coefficient of `obj2` by it.
! The degrees and the variable name do not change.
!
! Returns:
!   ans : `Polynomial1D_` - the scaled polynomial
!
! Examples
!
! - [test 1](|classes|Polynomial1D/examples/Multiplication_test_1.F90)
!
! See also: [[func_Multiplication_Int8_obj]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Multiplication_Int32_obj( obj1, obj2 ) RESULT( ans )
  INTEGER( Int32 ), INTENT( IN ) :: obj1
  !! the scalar factor
  CLASS( Polynomial1D_ ), INTENT( IN ) :: obj2
  !! the polynomial
  TYPE( Polynomial1D_ ) :: ans
  !! the product
END FUNCTION func_Multiplication_Int32_obj
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Multiplies a 64-bit integer by a polynomial
!
! Use it as `obj1 * obj2`.
! The code converts `obj1` to `REAL(DFP)` and multiplies each
! coefficient of `obj2` by it.
! The degrees and the variable name do not change.
!
! Returns:
!   ans : `Polynomial1D_` - the scaled polynomial
!
! Examples
!
! - [test 1](|classes|Polynomial1D/examples/Multiplication_test_1.F90)
!
! See also: [[func_Multiplication_Int8_obj]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Multiplication_Int64_obj( obj1, obj2 ) RESULT( ans )
  INTEGER( Int64 ), INTENT( IN ) :: obj1
  !! the scalar factor
  CLASS( Polynomial1D_ ), INTENT( IN ) :: obj2
  !! the polynomial
  TYPE( Polynomial1D_ ) :: ans
  !! the product
END FUNCTION func_Multiplication_Int64_obj
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Multiplies a 32-bit real number by a polynomial
!
! Use it as `obj1 * obj2`.
! The code converts `obj1` to `REAL(DFP)` and multiplies each
! coefficient of `obj2` by it.
! The degrees and the variable name do not change.
!
! Returns:
!   ans : `Polynomial1D_` - the scaled polynomial
!
! Examples
!
! - [test 1](|classes|Polynomial1D/examples/Multiplication_test_1.F90)
!
! See also: [[func_Multiplication_Int8_obj]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Multiplication_Real32_obj( obj1, obj2 ) &
  & RESULT( ans )
  REAL( Real32 ), INTENT( IN ) :: obj1
  !! the scalar factor
  CLASS( Polynomial1D_ ), INTENT( IN ) :: obj2
  !! the polynomial
  TYPE( Polynomial1D_ ) :: ans
  !! the product
END FUNCTION func_Multiplication_Real32_obj
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Multiplies a 64-bit real number by a polynomial
!
! Use it as `obj1 * obj2`.
! The code converts `obj1` to `REAL(DFP)` and multiplies each
! coefficient of `obj2` by it.
! The degrees and the variable name do not change.
!
! Returns:
!   ans : `Polynomial1D_` - the scaled polynomial
!
! Examples
!
! - [test 1](|classes|Polynomial1D/examples/Multiplication_test_1.F90)
!
! See also: [[func_Multiplication_Int8_obj]]

INTERFACE
MODULE ELEMENTAL FUNCTION func_Multiplication_Real64_obj( obj1, obj2 ) &
  & RESULT( ans )
  REAL( Real64 ), INTENT( IN ) :: obj1
  !! the scalar factor
  CLASS( Polynomial1D_ ), INTENT( IN ) :: obj2
  !! the polynomial
  TYPE( Polynomial1D_ ) :: ans
  !! the product
END FUNCTION func_Multiplication_Real64_obj
END INTERFACE
