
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

MODULE ChebyshevFirst1D_Class
USE String_Class, ONLY: String
USE GlobalData
USE AbstractBasis_Class
USE AbstractOrthopol1D_Class
IMPLICIT NONE
PRIVATE

!----------------------------------------------------------------------------
!                                                  ChebyshevFirst1D_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-03
! summary: Chebyshev orthogonal polynomial of the first kind
!
! `ChebyshevFirst1D_` holds the Chebyshev polynomial of the first kind in
! one variable. It extends [[AbstractOrthopol1D_]]. The data of the
! polynomial lives in the parent type.
!
! The polynomials are orthogonal on `[-1, 1]` with the weight function
! `1/sqrt(1-x^2)`. This type provides the weight function, the recurrence
! coefficients, the zeros and the Gauss-type quadrature rules.
!
! Use [[ChebyshevFirst1D]] or [[ChebyshevFirst1D_Pointer]] to create an
! object.
!
!{!pages/ChebyshevFirst1D_.md!}

TYPE, EXTENDS( AbstractOrthopol1D_ ) :: ChebyshevFirst1D_
  LOGICAL(LGT), PRIVATE :: keepChain = .FALSE.
  !! If true, the finalizer does not free the polynomials of lower order.
  !! The constructor `ChebyshevFirst1D` sets it to true
  CONTAINS
  PRIVATE
  !!
  !! @ConstructorMethods
  !!
  FINAL :: Orthopol_Final
  !! Finalizer
  !!
  !! @GetMethods
  !!
  PROCEDURE, PUBLIC, PASS( obj ) :: &
    & GetStringForUID => Orthopol_GetStringForUID
  !! Get String for unique ID
  PROCEDURE, PUBLIC, PASS( obj ) :: Weight => Orthopol_Weight
  !! Weight function
  PROCEDURE, PUBLIC, PASS( obj ) :: GetRecurrenceCoeff => &
    & Orthopol_GetRecurrenceCoeff
  !! Get recurrence coefficients
  PROCEDURE, PUBLIC, PASS( obj ) :: GetCoeffScale => &
    & Orthopol_GetCoeffScale
  !! Get recurrence coefficients and scaling coefficients
  PROCEDURE, PUBLIC, PASS( obj ) :: Zeros => Orthopol_Zeros
  !! zeros of polynomial
  PROCEDURE, PUBLIC, PASS( obj ) :: GaussQuadrature => &
    & Orthopol_GaussQuadrature
  !! Gauss quadrature points and weights
  PROCEDURE, PUBLIC, PASS( obj ) :: GaussRadauQuadrature => &
    &  Orthopol_GaussRadauQuadrature
  !! Gauss-Radau quadrature points
  PROCEDURE, PUBLIC, PASS( obj ) :: GaussLobattoQuadrature => &
    & Orthopol_GaussLobattoQuadrature
  !! Gauss-Lobatto quadrature points and weights
  !!
END TYPE ChebyshevFirst1D_

PUBLIC :: ChebyshevFirst1D_

!----------------------------------------------------------------------------
!                                           ChebyshevFirst1DPointer_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Pointer to a [[ChebyshevFirst1D_]] object
!
! This type wraps a pointer to `ChebyshevFirst1D_`. Use it to build arrays
! of pointers, because Fortran has no arrays of pointers.

TYPE :: ChebyshevFirst1DPointer_
  CLASS( ChebyshevFirst1D_ ), POINTER :: ptr => NULL()
  !! Pointer to the polynomial, null by default
END TYPE ChebyshevFirst1DPointer_

PUBLIC :: ChebyshevFirst1DPointer_

!----------------------------------------------------------------------------
!                                                  Final@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Finalizer of [[ChebyshevFirst1D_]]
!
! The compiler calls this routine when an object goes out of scope.
! It also calls it when you deallocate the object. The routine releases
! the memory held by the object.
!
! The routine does nothing for an object made by [[ChebyshevFirst1D1]].
! Call `DEALLOCATE` to free such an object.
!
! Changes:
!   - 2026-12-16: Skips the objects made by [[ChebyshevFirst1D1]]
!
! See also: [[ChebyshevFirst1D1]]

INTERFACE
MODULE SUBROUTINE Orthopol_Final( obj )
  TYPE( ChebyshevFirst1D_ ), INTENT( INOUT ) :: obj
    !! the polynomial to finalize
END SUBROUTINE Orthopol_Final
END INTERFACE

!----------------------------------------------------------------------------
!                                 ChebyshevFirst1D@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-04
! summary: Constructor for the Chebyshev polynomial of the first kind
!
! This function returns a [[ChebyshevFirst1D_]] object of order `n`.
!
! If `isMonic` is true and `isOrthonormal` is false, the leading
! coefficient of each polynomial is 1.
! If `isOrthonormal` is true, the polynomials are orthonormal up to
! the constant factor `sqrt(pi)`. See [[Orthopol_GetCoeffScale]].
!
! @note
! Call `DEALLOCATE` on the object when you no longer need it, and before
! you assign a new polynomial to it. The finalizer does not free it.
! @endnote
!
! @warning
! After the assignment `b = a`, both objects share the polynomials of
! lower order. Do not deallocate both `a` and `b`.
! @endwarning
!
! Changes:
!   - 2026-12-16: The object stays valid after the assignment. Before, the
!     finalizer of the function result freed its memory.
!
! Examples
!
! - [test 1](|classes|ChebyshevFirst1D/examples/ChebyshevFirst1D_test_1.F90)
!
! See also: [[ChebyshevFirst1D_Pointer1]], [[Orthopol_GetCoeffScale]]

INTERFACE
MODULE FUNCTION ChebyshevFirst1D1( varname, n, isMonic, &
    & isOrthonormal ) RESULT( ans )
  CHARACTER( LEN = * ), INTENT( IN ) :: varname
    !! name of the variable of the polynomial
  INTEGER( I4B ), INTENT( IN ) :: n
    !! order of the Chebyshev polynomial
  LOGICAL( LGT ), OPTIONAL, INTENT( IN ) :: isMonic
    !! if true, the leading coefficient of the polynomial is 1, unless
    !! `isOrthonormal` is also true.
    !! Default is `.FALSE.`
  LOGICAL( LGT ), OPTIONAL, INTENT( IN ) :: isOrthonormal
    !! if true, the polynomials are orthonormal up to a factor `sqrt(pi)`.
    !! Default is `.FALSE.`
  TYPE( ChebyshevFirst1D_ ) :: ans
    !! Chebyshev polynomial of first kind
END FUNCTION ChebyshevFirst1D1
END INTERFACE

INTERFACE ChebyshevFirst1D
  MODULE PROCEDURE ChebyshevFirst1D1
END INTERFACE ChebyshevFirst1D

PUBLIC :: ChebyshevFirst1D

!----------------------------------------------------------------------------
!                                ChebyshevFirst1D_Pointer@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-04
! summary: Pointer constructor for the Chebyshev polynomial of first kind
!
! This function allocates a [[ChebyshevFirst1D_]] object of order `n` and
! returns a pointer to it.
!
! If `isMonic` is true and `isOrthonormal` is false, the leading
! coefficient of each polynomial is 1.
! If `isOrthonormal` is true, the polynomials are orthonormal up to
! the constant factor `sqrt(pi)`. See [[Orthopol_GetCoeffScale]].
!
! @note
! The caller owns the returned object. Deallocate it when you no longer
! need it.
! @endnote
!
! Examples
!
! - [test 1](|classes|ChebyshevFirst1D/examples/ChebyshevFirst1D_Pointer_test_1.F90)
!
! See also: [[ChebyshevFirst1D1]]

INTERFACE
MODULE FUNCTION ChebyshevFirst1D_Pointer1( varname, n, &
  & isMonic, isOrthonormal ) RESULT( ans )
  CHARACTER( LEN = * ), INTENT( IN ) :: varname
    !! name of the variable of the polynomial
  INTEGER( I4B ), INTENT( IN ) :: n
    !! order of the Chebyshev polynomial
  LOGICAL( LGT ), OPTIONAL, INTENT( IN ) :: isMonic
    !! if true, the leading coefficient of the polynomial is 1, unless
    !! `isOrthonormal` is also true.
    !! Default is `.FALSE.`
  LOGICAL( LGT ), OPTIONAL, INTENT( IN ) :: isOrthonormal
    !! if true, the polynomials are orthonormal up to a factor `sqrt(pi)`.
    !! Default is `.FALSE.`
  CLASS( ChebyshevFirst1D_ ), POINTER :: ans
    !! Chebyshev polynomial of first kind
END FUNCTION ChebyshevFirst1D_Pointer1
END INTERFACE

INTERFACE ChebyshevFirst1D_Pointer
  MODULE PROCEDURE ChebyshevFirst1D_Pointer1
END INTERFACE ChebyshevFirst1D_Pointer

PUBLIC :: ChebyshevFirst1D_Pointer

!----------------------------------------------------------------------------
!                                                 GetStringForUID@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-03
! summary: Returns the string for the unique ID of the polynomial
!
! The string is `"T"`, then the order of the polynomial, then the name of
! the variable. For order 3 and variable `x`, it is `"T3x"`.
!
! Examples
!
! - [test 1](|classes|ChebyshevFirst1D/examples/GetStringForUID_test_1.F90)

INTERFACE
MODULE ELEMENTAL FUNCTION Orthopol_GetStringForUID( obj ) RESULT( ans )
  CLASS( ChebyshevFirst1D_ ), INTENT( IN ) :: obj
    !! the Chebyshev polynomial
  TYPE( String ) :: ans
    !! the unique ID string
END FUNCTION Orthopol_GetStringForUID
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Weight@GetMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-02
! summary: Evaluates the weight function
!
! This function returns the weight function of the Chebyshev polynomials
! of the first kind at the point `x`.
!
! @note
! At `x = 1` and `x = -1` the weight function is infinite. In that case
! the function returns 0.
! @endnote
!
! Formula:
!   $$ w(x) = \frac{1}{\sqrt{1-x^2}} $$
!
! Examples
!
! - [test 1](|classes|ChebyshevFirst1D/examples/Weight_test_1.F90)

INTERFACE
MODULE ELEMENTAL FUNCTION Orthopol_Weight( obj, x ) RESULT( ans )
  CLASS( ChebyshevFirst1D_ ), INTENT( IN ) :: obj
    !! the Chebyshev polynomial
  REAL( DFP ), INTENT( IN ) :: x
    !! the point of evaluation, in the range `[-1, 1]`
  REAL( DFP ) :: ans
    !! the value of the weight function at `x`
END FUNCTION Orthopol_Weight
END INTERFACE

!----------------------------------------------------------------------------
!                                               GetRecurrenceCoeff@GetMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-02
! summary: Returns the recurrence coefficients
!
! This function returns the first `n` recurrence coefficients of the
! Chebyshev polynomials of the first kind.
!
! Column 1 holds `alpha`, which is zero for every row. Column 2 holds
! `beta`. Row 0 of `beta` is `pi`, row 1 is 0.5 and the other rows are
! 0.25.
!
! Examples
!
! - [test 1](|classes|ChebyshevFirst1D/examples/GetRecurrenceCoeff_test_1.F90)
! - [test 2](|classes|ChebyshevFirst1D/examples/GetRecurrenceCoeff_test_2.F90)
!
! See also: [[Orthopol_GetCoeffScale]]

INTERFACE
MODULE PURE FUNCTION Orthopol_GetRecurrenceCoeff(obj, n) RESULT(ans)
  CLASS( ChebyshevFirst1D_ ), INTENT( IN ) :: obj
    !! the Chebyshev polynomial
  INTEGER( I4B ), INTENT( IN ) :: n
    !! number of rows to return
  REAL( DFP ) :: ans( 0:n-1, 1:2 )
    !! recurrence coefficients, rows `0:n-1`.
    !! Column 1 is `alpha` and column 2 is `beta`
END FUNCTION Orthopol_GetRecurrenceCoeff
END INTERFACE

!----------------------------------------------------------------------------
!                                                   GetCoeffScale@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns the recurrence and scaling coefficients
!
! This routine returns the first `n` recurrence coefficients in `coeff`
! and the matching scaling coefficients in `scale`. Together they define
! the polynomial of order `n`.
!
! The scaling depends on the options:
!
! 1. By default, column 1 of `scale` is 2 in every row except row 0.
!    Row 0 is 1.
! 2. If `isOrthonormal` is true, row 0 of column 1 is `sqrt(2)`.
! 3. If `isMonic` is true, every entry of `scale` is 1.
! 4. If both are true, column 1 is `1/sqrt(beta(i+1))` and column 2 is
!    `1/sqrt(beta(i+1)*beta(i))` for row `i`. Here `beta` is column 2
!    of the recurrence coefficients.
!
! Column 2 of `scale` is not set independently. In the non-monic case,
! row 0 equals row 0 of column 1. Each later row is the product of two
! consecutive entries of column 1.
!
! If `n` is less than 1, the routine sets no values. Then `coeff` and
! `scale` can have zero rows.
!
! @note
! The polynomial of order 0 is always 1, and its squared norm is `pi`.
! With `isOrthonormal`, every polynomial has the squared norm `pi`.
! Divide the polynomials by `sqrt(pi)` to get an orthonormal family.
! Options 2 and 4 give the same polynomials, which are not monic.
! @endnote
!
! Changes:
!   - 2026-12-16: Fixed an out-of-bounds write for `n = 0`.
!   - 2026-12-16: Fixed the scaling for `isOrthonormal` without `isMonic`.
!     Before, the polynomials did not have equal norms.
!
! Formula:
!   $$ P_0 = 1, \quad P_k = \sqrt{2} T_k, k \ge 1
!   \text{ with isOrthonormal} $$
!
! Examples
!
! - [test 1](|classes|ChebyshevFirst1D/examples/GetCoeffScale_test_1.F90)
! - [test 2](|classes|ChebyshevFirst1D/examples/GetCoeffScale_test_2.F90)
! - [test 3](|classes|ChebyshevFirst1D/examples/GetCoeffScale_test_3.F90)
!
! See also: [[Orthopol_GetRecurrenceCoeff]]

INTERFACE
MODULE PURE SUBROUTINE Orthopol_GetCoeffScale( obj, n, coeff, scale, &
  & isMonic, isOrthonormal )
  CLASS( ChebyshevFirst1D_ ), INTENT( IN ) :: obj
    !! the Chebyshev polynomial
  INTEGER( I4B ), INTENT( IN ) :: n
    !! order of the polynomial, the number of rows returned
  REAL( DFP ), INTENT( OUT ) :: coeff(0:,1:)
    !! recurrence coefficients, rows `0:n-1`.
    !! Column 1 is `alpha` and column 2 is `beta`
  REAL( DFP ), INTENT( OUT ) :: scale(0:,1:)
    !! scaling coefficients, rows `0:n-1` and two columns
  LOGICAL( LGT ), OPTIONAL, INTENT( IN ) :: isMonic
    !! if true, the leading coefficient of the polynomial is 1, unless
    !! `isOrthonormal` is also true.
    !! Default is `.FALSE.`
  LOGICAL( LGT ), OPTIONAL, INTENT( IN ) :: isOrthonormal
    !! if true, the polynomials are orthonormal up to a factor `sqrt(pi)`.
    !! Default is `.FALSE.`
END SUBROUTINE Orthopol_GetCoeffScale
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Zeros@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-02
! summary: Returns the zeros of the Chebyshev polynomial
!
! This function returns the `n` zeros of the polynomial, where `n` is its
! order. The zeros are in increasing order.
!
! Formula:
!   $$ x_i = -\cos\left(\frac{(2i-1)\pi}{2n}\right), i=1,\ldots,n $$
!
! Examples
!
! - [test 1](|classes|ChebyshevFirst1D/examples/Zeros_test_1.F90)

INTERFACE
MODULE FUNCTION Orthopol_Zeros( obj ) RESULT( ans )
  CLASS( ChebyshevFirst1D_ ), INTENT( IN ) :: obj
    !! the Chebyshev polynomial
  REAL( DFP ), ALLOCATABLE :: ans( : )
    !! the zeros, of size `n`
END FUNCTION Orthopol_Zeros
END INTERFACE

!----------------------------------------------------------------------------
!                                                 GaussQuadrature@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-03
! summary: Returns Gauss quadrature points and weights
!
! This function returns the Gauss-Chebyshev rule with `n` points, where
! `n` is the order of the polynomial. The rule integrates against the
! weight function `1/sqrt(1-x^2)` on `[-1, 1]`.
!
! The points are the zeros of the polynomial. Every weight is `pi/n`.
!
! Formula:
!   $$ x_i = -\cos\left(\frac{(2i-1)\pi}{2n}\right), w_i = \frac{\pi}{n},
!   i=1,\ldots,n $$
!
! Examples
!
! - [test 1](|classes|ChebyshevFirst1D/examples/GaussQuadrature_test_1.F90)
!
! See also: [[Orthopol_Zeros]]

INTERFACE
MODULE FUNCTION Orthopol_GaussQuadrature( obj ) RESULT( ans )
  CLASS( ChebyshevFirst1D_ ), INTENT( IN ) :: obj
    !! the Chebyshev polynomial
  REAL( DFP ), ALLOCATABLE :: ans( :, : )
    !! quadrature rule of shape `n` by 2.
    !! Column 1 holds the points and column 2 holds the weights
END FUNCTION Orthopol_GaussQuadrature
END INTERFACE

!----------------------------------------------------------------------------
!                                            GaussRadauQuadrature@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-03
! summary: Returns Gauss-Radau quadrature points and weights
!
! This function returns the Gauss-Radau-Chebyshev rule with `n+1`
! points, where `n` is the order of the polynomial. The rule integrates
! against the weight function `1/sqrt(1-x^2)` on `[-1, 1]`.
!
! The points are in increasing order. A negative `a` includes the left
! end point `-1`. Any other `a` includes the right end point `1`.
!
! The weight is `pi/(2n+1)` at the fixed end point and `2*pi/(2n+1)` at
! the other points. The weights sum to `pi`.
!
! Changes:
!   - 2026-12-16: Fixed the weights, which were half the correct values.
!     The routine now uses the argument `a`.
!
! Formula:
!   $$ x_i = -\cos\left(\frac{(2i+c) \pi}{2n+1}\right), i=0,\ldots,n $$
!   $$ c = 0 \text{ for } a < 0, \quad c = 1 \text{ otherwise} $$
!
! Examples
!
! - [test 1](|classes|ChebyshevFirst1D/examples/GaussRadauQuadrature_test_1.F90)
!
! See also: [[Orthopol_GaussQuadrature]]

INTERFACE
MODULE FUNCTION Orthopol_GaussRadauQuadrature( obj, a ) RESULT( ans )
  CLASS( ChebyshevFirst1D_ ), INTENT( IN ) :: obj
    !! the Chebyshev polynomial
  REAL( DFP ), INTENT( IN ) :: a
    !! the fixed end point, either `+1` or `-1`
  REAL( DFP ), ALLOCATABLE :: ans( :, : )
    !! quadrature rule of shape `n+1` by 2.
    !! Column 1 holds the points and column 2 holds the weights
END FUNCTION Orthopol_GaussRadauQuadrature
END INTERFACE

!----------------------------------------------------------------------------
!                                          GaussLobattoQuadrature@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-03
! summary: Returns Gauss-Lobatto quadrature points and weights
!
! This function returns the Gauss-Lobatto-Chebyshev rule with `n+2`
! points, where `n` is the order of the polynomial. The rule integrates
! against the weight function `1/sqrt(1-x^2)` on `[-1, 1]`.
!
! The first and last points are the end points `-1` and `1`. The weights
! are all equal to `pi/(n+1)`, except the two end weights, which are
! half of that.
!
! Formula:
!   $$ x_i = -\cos\left(\frac{i \pi}{n+1}\right), i=0,\ldots,n+1 $$
!
! Examples
!
! - [test 1](|classes|ChebyshevFirst1D/examples/GaussLobattoQuadrature_test_1.F90)
!
! See also: [[Orthopol_GaussQuadrature]]

INTERFACE
MODULE FUNCTION Orthopol_GaussLobattoQuadrature( obj ) RESULT( ans )
  CLASS( ChebyshevFirst1D_ ), INTENT( IN ) :: obj
    !! the Chebyshev polynomial
  REAL( DFP ), ALLOCATABLE :: ans( :, : )
    !! quadrature rule of shape `n+2` by 2.
    !! Column 1 holds the points and column 2 holds the weights
END FUNCTION Orthopol_GaussLobattoQuadrature
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE ChebyshevFirst1D_Class
