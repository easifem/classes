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
  MODULE PROCEDURE &
    ! & func_Multiplication_mono_mono, &
    & func_Multiplication_mono_Int8, &
    & func_Multiplication_mono_Int16, &
    & func_Multiplication_mono_Int32, &
    & func_Multiplication_mono_Int64, &
    & func_Multiplication_mono_Real32, &
    & func_Multiplication_mono_Real64, &
    & func_Multiplication_Int8_mono, &
    & func_Multiplication_Int16_mono, &
    & func_Multiplication_Int32_mono, &
    & func_Multiplication_Int64_mono, &
    & func_Multiplication_Real32_mono, &
    & func_Multiplication_Real64_mono
END INTERFACE OPERATOR(*)

PUBLIC :: OPERATOR(*)

!----------------------------------------------------------------------------
!                                            Multiplication@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Multiplies two monomials and returns a polynomial
!
! Each monomial counts with coefficient 1.
! The result has one term with coefficient 1.
! Its degree is the sum of the two degrees.
! The variable name comes from `obj1`.
!
! @note
! This function is not part of the generic `OPERATOR(*)`.
! The module does not make it public, so user code cannot call it.
! For `x^m * x^n`, use the operator `*` of `Monomial1D_` instead.
! It returns a `Monomial1D_`.
! @endnote
!
! Returns:
!   ans : `Polynomial1D_` - the product of the two monomials
!
! See also: [[func_Multiplication_mono_Int8]]

INTERFACE
  MODULE ELEMENTAL FUNCTION func_Multiplication_mono_mono(obj1, obj2) &
      & RESULT(Ans)
    CLASS(Monomial1D_), INTENT(IN) :: obj1
    !! the first monomial
    CLASS(Monomial1D_), INTENT(IN) :: obj2
    !! the second monomial
    TYPE(Polynomial1D_) :: ans
    !! the product
  END FUNCTION func_Multiplication_mono_mono
END INTERFACE

!----------------------------------------------------------------------------
!                                             Multiplication@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Multiplies a monomial by an 8-bit integer, returns a polynomial
!
! Use it as `obj1 * obj2`.
! The result has one term.
! Its degree is the degree of `obj1`.
! Its coefficient is `obj2`, converted to `REAL(DFP)`.
! The variable name comes from `obj1`.
!
! Returns:
!   ans : `Polynomial1D_` - a polynomial with one term
!
! Examples
!
! - [test 1](|classes|Polynomial1D/examples/Multiplication_test_1.F90)
!   (block 4, monomial times a real)
!
! See also: [[func_Multiplication_Int8_mono]]

INTERFACE
  MODULE ELEMENTAL FUNCTION func_Multiplication_mono_Int8(obj1, obj2) &
    & RESULT(ans)
    CLASS(Monomial1D_), INTENT(IN) :: obj1
    !! the monomial
    INTEGER(Int8), INTENT(IN) :: obj2
    !! the scalar factor
    TYPE(Polynomial1D_) :: ans
    !! the product
  END FUNCTION func_Multiplication_mono_Int8
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Multiplies a monomial by a 16-bit integer, returns a polynomial
!
! Use it as `obj1 * obj2`.
! The result has one term.
! Its degree is the degree of `obj1`.
! Its coefficient is `obj2`, converted to `REAL(DFP)`.
! The variable name comes from `obj1`.
!
! Returns:
!   ans : `Polynomial1D_` - a polynomial with one term
!
! See also: [[func_Multiplication_mono_Int8]]

INTERFACE
  MODULE ELEMENTAL FUNCTION func_Multiplication_mono_Int16(obj1, obj2) &
    & RESULT(ans)
    CLASS(Monomial1D_), INTENT(IN) :: obj1
    !! the monomial
    INTEGER(Int16), INTENT(IN) :: obj2
    !! the scalar factor
    TYPE(Polynomial1D_) :: ans
    !! the product
  END FUNCTION func_Multiplication_mono_Int16
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Multiplies a monomial by a 32-bit integer, returns a polynomial
!
! Use it as `obj1 * obj2`.
! The result has one term.
! Its degree is the degree of `obj1`.
! Its coefficient is `obj2`, converted to `REAL(DFP)`.
! The variable name comes from `obj1`.
!
! Returns:
!   ans : `Polynomial1D_` - a polynomial with one term
!
! See also: [[func_Multiplication_mono_Int8]]

INTERFACE
  MODULE ELEMENTAL FUNCTION func_Multiplication_mono_Int32(obj1, obj2) &
    & RESULT(ans)
    CLASS(Monomial1D_), INTENT(IN) :: obj1
    !! the monomial
    INTEGER(Int32), INTENT(IN) :: obj2
    !! the scalar factor
    TYPE(Polynomial1D_) :: ans
    !! the product
  END FUNCTION func_Multiplication_mono_Int32
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Multiplies a monomial by a 64-bit integer, returns a polynomial
!
! Use it as `obj1 * obj2`.
! The result has one term.
! Its degree is the degree of `obj1`.
! Its coefficient is `obj2`, converted to `REAL(DFP)`.
! The variable name comes from `obj1`.
!
! Returns:
!   ans : `Polynomial1D_` - a polynomial with one term
!
! See also: [[func_Multiplication_mono_Int8]]

INTERFACE
  MODULE ELEMENTAL FUNCTION func_Multiplication_mono_Int64(obj1, obj2) &
    & RESULT(ans)
    CLASS(Monomial1D_), INTENT(IN) :: obj1
    !! the monomial
    INTEGER(Int64), INTENT(IN) :: obj2
    !! the scalar factor
    TYPE(Polynomial1D_) :: ans
    !! the product
  END FUNCTION func_Multiplication_mono_Int64
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Multiplies a monomial by a 32-bit real, returns a polynomial
!
! Use it as `obj1 * obj2`.
! The result has one term.
! Its degree is the degree of `obj1`.
! Its coefficient is `obj2`, converted to `REAL(DFP)`.
! The variable name comes from `obj1`.
!
! Returns:
!   ans : `Polynomial1D_` - a polynomial with one term
!
! See also: [[func_Multiplication_mono_Int8]]

INTERFACE
  MODULE ELEMENTAL FUNCTION func_Multiplication_mono_Real32(obj1, obj2) &
    & RESULT(ans)
    CLASS(Monomial1D_), INTENT(IN) :: obj1
    !! the monomial
    REAL(Real32), INTENT(IN) :: obj2
    !! the scalar factor
    TYPE(Polynomial1D_) :: ans
    !! the product
  END FUNCTION func_Multiplication_mono_Real32
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Multiplies a monomial by a 64-bit real, returns a polynomial
!
! Use it as `obj1 * obj2`.
! The result has one term.
! Its degree is the degree of `obj1`.
! Its coefficient is `obj2`.
! The variable name comes from `obj1`.
!
! Returns:
!   ans : `Polynomial1D_` - a polynomial with one term
!
! Examples
!
! - [test 1](|classes|Polynomial1D/examples/Multiplication_test_1.F90)
!
! See also: [[func_Multiplication_mono_Int8]]

INTERFACE
  MODULE ELEMENTAL FUNCTION func_Multiplication_mono_Real64(obj1, obj2) &
    & RESULT(ans)
    CLASS(Monomial1D_), INTENT(IN) :: obj1
    !! the monomial
    REAL(Real64), INTENT(IN) :: obj2
    !! the scalar factor
    TYPE(Polynomial1D_) :: ans
    !! the product
  END FUNCTION func_Multiplication_mono_Real64
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Multiplies an 8-bit integer by a monomial, returns a polynomial
!
! Use it as `obj1 * obj2`.
! The result has one term.
! Its degree is the degree of `obj2`.
! Its coefficient is `obj1`, converted to `REAL(DFP)`.
! The variable name comes from `obj2`.
!
! Returns:
!   ans : `Polynomial1D_` - a polynomial with one term
!
! See also: [[func_Multiplication_mono_Int8]]

INTERFACE
  MODULE ELEMENTAL FUNCTION func_Multiplication_Int8_mono(obj1, obj2) &
    & RESULT(ans)
    INTEGER(Int8), INTENT(IN) :: obj1
    !! the scalar factor
    CLASS(Monomial1D_), INTENT(IN) :: obj2
    !! the monomial
    TYPE(Polynomial1D_) :: ans
    !! the product
  END FUNCTION func_Multiplication_Int8_mono
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Multiplies a 16-bit integer by a monomial, returns a polynomial
!
! Use it as `obj1 * obj2`.
! The result has one term.
! Its degree is the degree of `obj2`.
! Its coefficient is `obj1`, converted to `REAL(DFP)`.
! The variable name comes from `obj2`.
!
! Returns:
!   ans : `Polynomial1D_` - a polynomial with one term
!
! See also: [[func_Multiplication_mono_Int8]]

INTERFACE
  MODULE ELEMENTAL FUNCTION func_Multiplication_Int16_mono(obj1, obj2) &
    & RESULT(ans)
    INTEGER(Int16), INTENT(IN) :: obj1
    !! the scalar factor
    CLASS(Monomial1D_), INTENT(IN) :: obj2
    !! the monomial
    TYPE(Polynomial1D_) :: ans
    !! the product
  END FUNCTION func_Multiplication_Int16_mono
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Multiplies a 32-bit integer by a monomial, returns a polynomial
!
! Use it as `obj1 * obj2`.
! The result has one term.
! Its degree is the degree of `obj2`.
! Its coefficient is `obj1`, converted to `REAL(DFP)`.
! The variable name comes from `obj2`.
!
! Returns:
!   ans : `Polynomial1D_` - a polynomial with one term
!
! Examples
!
! - [test 1](|classes|Polynomial1D/examples/Multiplication_test_1.F90)
!
! See also: [[func_Multiplication_mono_Int8]]

INTERFACE
  MODULE ELEMENTAL FUNCTION func_Multiplication_Int32_mono(obj1, obj2) &
    & RESULT(ans)
    INTEGER(Int32), INTENT(IN) :: obj1
    !! the scalar factor
    CLASS(Monomial1D_), INTENT(IN) :: obj2
    !! the monomial
    TYPE(Polynomial1D_) :: ans
    !! the product
  END FUNCTION func_Multiplication_Int32_mono
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Multiplies a 64-bit integer by a monomial, returns a polynomial
!
! Use it as `obj1 * obj2`.
! The result has one term.
! Its degree is the degree of `obj2`.
! Its coefficient is `obj1`, converted to `REAL(DFP)`.
! The variable name comes from `obj2`.
!
! Returns:
!   ans : `Polynomial1D_` - a polynomial with one term
!
! Examples
!
! - [test 1](|classes|Polynomial1D/examples/Multiplication_test_1.F90)
!
! See also: [[func_Multiplication_mono_Int8]]

INTERFACE
  MODULE ELEMENTAL FUNCTION func_Multiplication_Int64_mono(obj1, obj2) &
    & RESULT(ans)
    INTEGER(Int64), INTENT(IN) :: obj1
    !! the scalar factor
    CLASS(Monomial1D_), INTENT(IN) :: obj2
    !! the monomial
    TYPE(Polynomial1D_) :: ans
    !! the product
  END FUNCTION func_Multiplication_Int64_mono
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Multiplies a 32-bit real by a monomial, returns a polynomial
!
! Use it as `obj1 * obj2`.
! The result has one term.
! Its degree is the degree of `obj2`.
! Its coefficient is `obj1`, converted to `REAL(DFP)`.
! The variable name comes from `obj2`.
!
! Returns:
!   ans : `Polynomial1D_` - a polynomial with one term
!
! Examples
!
! - [test 1](|classes|Polynomial1D/examples/Multiplication_test_1.F90)
!
! See also: [[func_Multiplication_mono_Int8]]

INTERFACE
  MODULE ELEMENTAL FUNCTION func_Multiplication_Real32_mono(obj1, obj2) &
    & RESULT(ans)
    REAL(Real32), INTENT(IN) :: obj1
    !! the scalar factor
    CLASS(Monomial1D_), INTENT(IN) :: obj2
    !! the monomial
    TYPE(Polynomial1D_) :: ans
    !! the product
  END FUNCTION func_Multiplication_Real32_mono
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Multiplies a 64-bit real by a monomial, returns a polynomial
!
! Use it as `obj1 * obj2`.
! The result has one term.
! Its degree is the degree of `obj2`.
! Its coefficient is `obj1`, converted to `REAL(DFP)`.
! The variable name comes from `obj2`.
!
! Returns:
!   ans : `Polynomial1D_` - a polynomial with one term
!
! Examples
!
! - [test 1](|classes|Polynomial1D/examples/Multiplication_test_1.F90)
!
! See also: [[func_Multiplication_mono_Int8]]

INTERFACE
  MODULE ELEMENTAL FUNCTION func_Multiplication_Real64_mono(obj1, obj2) &
    & RESULT(ans)
    REAL(Real64), INTENT(IN) :: obj1
    !! the scalar factor
    CLASS(Monomial1D_), INTENT(IN) :: obj2
    !! the monomial
    TYPE(Polynomial1D_) :: ans
    !! the product
  END FUNCTION func_Multiplication_Real64_mono
END INTERFACE
