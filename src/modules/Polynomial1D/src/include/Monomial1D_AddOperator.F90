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
  MODULE PROCEDURE func_Add_mono_mono, func_Add_mono_Int8, &
    & func_Add_mono_Int16, func_Add_mono_Int32, func_Add_mono_Int64, &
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
! date: 2022-05-14
! summary: Adds two monomials and returns a polynomial
!
! Use it as `obj1 + obj2`.
! Each monomial counts with coefficient 1.
! If both have the same degree, the result has one term with
! coefficient 2.
! The variable name comes from `obj1`.
!
! Returns:
!   ans : `Polynomial1D_` - the sum of the two monomials
!
! Examples
!
! - [test 1](|classes|Polynomial1D/examples/Add_test_1.F90)
!
! See also: [[func_Add_mono_Int8]]

INTERFACE
  MODULE ELEMENTAL FUNCTION func_Add_mono_mono(obj1, obj2) RESULT(Ans)
    CLASS(Monomial1D_), INTENT(IN) :: obj1
    !! the first monomial
    CLASS(Monomial1D_), INTENT(IN) :: obj2
    !! the second monomial
    TYPE(Polynomial1D_) :: ans
    !! the sum
  END FUNCTION func_Add_mono_mono
END INTERFACE

!----------------------------------------------------------------------------
!                                                       Add@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Adds a scalar to a monomial and returns a polynomial
!
! Use it as `obj1 + obj2`.
! The result has the monomial with coefficient 1 and a constant term.
! The constant is `obj2` converted to `REAL(DFP)`.
! The variable name comes from `obj1`.
!
! Each scalar kind has its own function.
! `func_Add_mono_Int8`, `func_Add_mono_Int16`, `func_Add_mono_Int32`
! and `func_Add_mono_Int64` take integers.
! `func_Add_mono_Real32` and `func_Add_mono_Real64` take reals.
!
! Returns:
!   ans : `Polynomial1D_` - the sum of `obj1` and `obj2`
!
! Examples
!
! - [test 1](|classes|Polynomial1D/examples/Add_test_1.F90)
!
! See also: [[func_Add_mono_mono]]

INTERFACE
  MODULE ELEMENTAL FUNCTION func_Add_mono_Int8(obj1, obj2) RESULT(Ans)
    CLASS(Monomial1D_), INTENT(IN) :: obj1
    !! the monomial
    INTEGER(Int8), INTENT(IN) :: obj2
    !! the integer to add
    TYPE(Polynomial1D_) :: ans
    !! the sum
  END FUNCTION func_Add_mono_Int8
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

INTERFACE
  MODULE ELEMENTAL FUNCTION func_Add_mono_Int16(obj1, obj2) RESULT(Ans)
    CLASS(Monomial1D_), INTENT(IN) :: obj1
    !! the monomial
    INTEGER(Int16), INTENT(IN) :: obj2
    !! the integer to add
    TYPE(Polynomial1D_) :: ans
    !! the sum
  END FUNCTION func_Add_mono_Int16
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

INTERFACE
  MODULE ELEMENTAL FUNCTION func_Add_mono_Int32(obj1, obj2) RESULT(Ans)
    CLASS(Monomial1D_), INTENT(IN) :: obj1
    !! the monomial
    INTEGER(Int32), INTENT(IN) :: obj2
    !! the integer to add
    TYPE(Polynomial1D_) :: ans
    !! the sum
  END FUNCTION func_Add_mono_Int32
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

INTERFACE
  MODULE ELEMENTAL FUNCTION func_Add_mono_Int64(obj1, obj2) RESULT(Ans)
    CLASS(Monomial1D_), INTENT(IN) :: obj1
    !! the monomial
    INTEGER(Int64), INTENT(IN) :: obj2
    !! the integer to add
    TYPE(Polynomial1D_) :: ans
    !! the sum
  END FUNCTION func_Add_mono_Int64
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

INTERFACE
  MODULE ELEMENTAL FUNCTION func_Add_mono_Real32(obj1, obj2) RESULT(Ans)
    CLASS(Monomial1D_), INTENT(IN) :: obj1
    !! the monomial
    REAL(Real32), INTENT(IN) :: obj2
    !! the real number to add
    TYPE(Polynomial1D_) :: ans
    !! the sum
  END FUNCTION func_Add_mono_Real32
END INTERFACE

!----------------------------------------------------------------------------
!                                                       Add@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Adds a `Real64` scalar to a monomial and returns a polynomial
!
! Use it as `obj1 + obj2`.
! The result has the monomial with coefficient 1 and a constant term.
! The constant is `obj2`.
! The variable name comes from `obj1`.
!
! Returns:
!   ans : `Polynomial1D_` - the sum of `obj1` and `obj2`
!
! Examples
!
! - [test 1](|classes|Polynomial1D/examples/Add_test_1.F90)
!
! See also: [[func_Add_mono_Int8]]

INTERFACE
  MODULE ELEMENTAL FUNCTION func_Add_mono_Real64(obj1, obj2) RESULT(Ans)
    CLASS(Monomial1D_), INTENT(IN) :: obj1
    !! the monomial
    REAL(Real64), INTENT(IN) :: obj2
    !! the real number to add
    TYPE(Polynomial1D_) :: ans
    !! the sum
  END FUNCTION func_Add_mono_Real64
END INTERFACE

!----------------------------------------------------------------------------
!                                                       Add@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Adds a monomial to a scalar and returns a polynomial
!
! Use it as `obj1 + obj2`.
! The result has the monomial with coefficient 1 and a constant term.
! The constant is `obj1` converted to `REAL(DFP)`.
! The variable name comes from `obj2`.
!
! Each scalar kind has its own function.
! `func_Add_Int8_mono`, `func_Add_Int16_mono`, `func_Add_Int32_mono`
! and `func_Add_Int64_mono` take integers.
! `func_Add_Real32_mono` and `func_Add_Real64_mono` take reals.
!
! Returns:
!   ans : `Polynomial1D_` - the sum of `obj1` and `obj2`
!
! Examples
!
! - [test 1](|classes|Polynomial1D/examples/Add_test_1.F90)
!
! See also: [[func_Add_mono_Int8]]

INTERFACE
  MODULE ELEMENTAL FUNCTION func_Add_Int8_mono(obj1, obj2) RESULT(Ans)
    INTEGER(Int8), INTENT(IN) :: obj1
    !! the integer to add
    CLASS(Monomial1D_), INTENT(IN) :: obj2
    !! the monomial
    TYPE(Polynomial1D_) :: ans
    !! the sum
  END FUNCTION func_Add_Int8_mono
END INTERFACE

!----------------------------------------------------------------------------
!                                                       Add@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Adds a monomial to an `Int16` scalar and returns a polynomial
!
! Use it as `obj1 + obj2`.
! The result has the monomial with coefficient 1 and a constant term.
! The constant is `obj1` converted to `REAL(DFP)`.
! The variable name comes from `obj2`.
!
! Returns:
!   ans : `Polynomial1D_` - the sum of `obj1` and `obj2`
!
! Examples
!
! - [test 1](|classes|Polynomial1D/examples/Add_test_1.F90)
!
! See also: [[func_Add_Int8_mono]]

INTERFACE
  MODULE ELEMENTAL FUNCTION func_Add_Int16_mono(obj1, obj2) RESULT(Ans)
    INTEGER(Int16), INTENT(IN) :: obj1
    !! the integer to add
    CLASS(Monomial1D_), INTENT(IN) :: obj2
    !! the monomial
    TYPE(Polynomial1D_) :: ans
    !! the sum
  END FUNCTION func_Add_Int16_mono
END INTERFACE

!----------------------------------------------------------------------------
!                                                       Add@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Adds a monomial to an `Int32` scalar and returns a polynomial
!
! Use it as `obj1 + obj2`.
! The result has the monomial with coefficient 1 and a constant term.
! The constant is `obj1` converted to `REAL(DFP)`.
! The variable name comes from `obj2`.
!
! Returns:
!   ans : `Polynomial1D_` - the sum of `obj1` and `obj2`
!
! Examples
!
! - [test 1](|classes|Polynomial1D/examples/Add_test_1.F90)
!
! See also: [[func_Add_Int8_mono]]

INTERFACE
  MODULE ELEMENTAL FUNCTION func_Add_Int32_mono(obj1, obj2) RESULT(Ans)
    INTEGER(Int32), INTENT(IN) :: obj1
    !! the integer to add
    CLASS(Monomial1D_), INTENT(IN) :: obj2
    !! the monomial
    TYPE(Polynomial1D_) :: ans
    !! the sum
  END FUNCTION func_Add_Int32_mono
END INTERFACE

!----------------------------------------------------------------------------
!                                                       Add@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Adds a monomial to an `Int64` scalar and returns a polynomial
!
! Use it as `obj1 + obj2`.
! The result has the monomial with coefficient 1 and a constant term.
! The constant is `obj1` converted to `REAL(DFP)`.
! The variable name comes from `obj2`.
!
! Returns:
!   ans : `Polynomial1D_` - the sum of `obj1` and `obj2`
!
! Examples
!
! - [test 1](|classes|Polynomial1D/examples/Add_test_1.F90)
!
! See also: [[func_Add_Int8_mono]]

INTERFACE
  MODULE ELEMENTAL FUNCTION func_Add_Int64_mono(obj1, obj2) RESULT(Ans)
    INTEGER(Int64), INTENT(IN) :: obj1
    !! the integer to add
    CLASS(Monomial1D_), INTENT(IN) :: obj2
    !! the monomial
    TYPE(Polynomial1D_) :: ans
    !! the sum
  END FUNCTION func_Add_Int64_mono
END INTERFACE

!----------------------------------------------------------------------------
!                                                       Add@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Adds a monomial to a `Real32` scalar and returns a polynomial
!
! Use it as `obj1 + obj2`.
! The result has the monomial with coefficient 1 and a constant term.
! The constant is `obj1` converted to `REAL(DFP)`.
! The variable name comes from `obj2`.
!
! Returns:
!   ans : `Polynomial1D_` - the sum of `obj1` and `obj2`
!
! Examples
!
! - [test 1](|classes|Polynomial1D/examples/Add_test_1.F90)
!
! See also: [[func_Add_Int8_mono]]

INTERFACE
  MODULE ELEMENTAL FUNCTION func_Add_Real32_mono(obj1, obj2) RESULT(Ans)
    REAL(Real32), INTENT(IN) :: obj1
    !! the real number to add
    CLASS(Monomial1D_), INTENT(IN) :: obj2
    !! the monomial
    TYPE(Polynomial1D_) :: ans
    !! the sum
  END FUNCTION func_Add_Real32_mono
END INTERFACE

!----------------------------------------------------------------------------
!                                                       Add@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Adds a monomial to a `Real64` scalar and returns a polynomial
!
! Use it as `obj1 + obj2`.
! The result has the monomial with coefficient 1 and a constant term.
! The constant is `obj1`.
! The variable name comes from `obj2`.
!
! Returns:
!   ans : `Polynomial1D_` - the sum of `obj1` and `obj2`
!
! Examples
!
! - [test 1](|classes|Polynomial1D/examples/Add_test_1.F90)
!
! See also: [[func_Add_Int8_mono]]

INTERFACE
  MODULE ELEMENTAL FUNCTION func_Add_Real64_mono(obj1, obj2) RESULT(Ans)
    REAL(Real64), INTENT(IN) :: obj1
    !! the real number to add
    CLASS(Monomial1D_), INTENT(IN) :: obj2
    !! the monomial
    TYPE(Polynomial1D_) :: ans
    !! the sum
  END FUNCTION func_Add_Real64_mono
END INTERFACE
