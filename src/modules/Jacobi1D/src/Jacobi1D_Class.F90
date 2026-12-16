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

MODULE Jacobi1D_Class
USE String_Class, ONLY: String
USE GlobalData
USE AbstractOrthopol1D_Class
IMPLICIT NONE
PRIVATE

!----------------------------------------------------------------------------
!                                                                 Jacobi1D_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Jacobi polynomial of one variable
!
! `Jacobi1D_` is a Jacobi orthogonal polynomial on the interval
! `[-1, 1]`. It extends `AbstractOrthopol1D_`, so it evaluates through
! the three-term recurrence of the parent class.
!
! The type adds the two shape parameters `alpha` and `beta` of the
! Jacobi weight. Both must be greater than -1. They default to 0, which
! gives the Legendre polynomial.
!
! Use [[Jacobi1D1]] or [[Jacobi1D_Pointer1]] to create an object.
! The type also provides the zeros and the Gauss, Gauss-Radau and
! Gauss-Lobatto quadrature rules of the polynomial.
!
! See also: [[AbstractOrthopol1D_]]

TYPE, EXTENDS(AbstractOrthopol1D_) :: Jacobi1D_
  PRIVATE
  REAL(DFP) :: alpha = 0.0_DFP
    !! First Jacobi parameter, `alpha + 1 > 0`
  REAL(DFP) :: beta = 0.0_DFP
    !! Second Jacobi parameter, `beta + 1 > 0`
CONTAINS
  !!
  !! @ConstructorMethods
  !!
  FINAL :: Orthopol_Final
  !! Finalizer
  !!
  !! @GetMethods
  !!
  PROCEDURE, PUBLIC, PASS(obj) :: GetStringForUID => &
    & Orthopol_GetStringForUID
  !! Get string for creating UID
  PROCEDURE, PUBLIC, PASS(obj) :: Weight => Orthopol_Weight
  !! Weight of orthogonal polynomials
  PROCEDURE, PUBLIC, PASS(obj) :: GetRecurrenceCoeff => &
    & Orthopol_GetRecurrenceCoeff
  !! Get the recurrence coefficients
  PROCEDURE, PUBLIC, PASS(obj) :: GetCoeffScale => &
    & Orthopol_GetCoeffScale
  !! Get recurrence coefficient
  PROCEDURE, PUBLIC, PASS(obj) :: Zeros => Orthopol_Zeros
  !! zeros of polynomial
  PROCEDURE, PUBLIC, PASS(obj) :: GaussQuadrature => &
    & Orthopol_GaussQuadrature
  !! Gauss quadrature points and weights
  PROCEDURE, PUBLIC, PASS(obj) :: GaussRadauQuadrature => &
    & Orthopol_GaussRadauQuadrature
  !! Gauss-Radau quadrature points
  PROCEDURE, PUBLIC, PASS(obj) :: GaussLobattoQuadrature => &
    & Orthopol_GaussLobattoQuadrature
  PROCEDURE, PUBLIC, PASS(obj) :: BasisEvalGradientScalar => &
    & Orthopol_BasisEvalGradientScalar
  !! Evaluate grad of all the basis (n=0,1,...,n) at a given point
  PROCEDURE, PUBLIC, PASS(obj) :: BasisEvalGradientVector => &
    & Orthopol_BasisEvalGradientVector
  !! Evaluate grad of all the basis (n=0,1,...,n) at several points
  !!
  !! @SetMethods
  !!
  PROCEDURE, PUBLIC, PASS(obj) :: SetJacobiParam => &
    & Orthopol_SetJacobiParam
END TYPE Jacobi1D_

PUBLIC :: Jacobi1D_

!----------------------------------------------------------------------------
!                                                 Jacobi1DPointer_
!----------------------------------------------------------------------------

TYPE :: Jacobi1DPointer_
  CLASS(Jacobi1D_), POINTER :: ptr => NULL()
END TYPE Jacobi1DPointer_

PUBLIC :: Jacobi1DPointer_

!----------------------------------------------------------------------------
!                                     Jacobi1D@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-02
! summary: Creates a Jacobi polynomial of order `n`
!
! Returns a `Jacobi1D_` object of order `n` with parameters `alpha`
! and `beta`. The object also holds the polynomials of lower order
! that its recurrence needs.
!
! By default the polynomial is neither monic nor orthonormal.
! Set `isMonic` to get a leading coefficient of one.
! Set `isOrthonormal` to get unit norm.
!
! Examples
!
! - [test 1](|classes|Jacobi1D/examples/Jacobi1D_test_1.F90)
!
! See also: [[Jacobi1D_Pointer1]]

INTERFACE
  MODULE FUNCTION Jacobi1D1(varname, n, alpha, beta, &
    & isMonic, isOrthonormal) RESULT(ans)
    CHARACTER(LEN=*), INTENT(IN) :: varname
    !! name of the variable of the polynomial
    INTEGER(I4B), INTENT(IN) :: n
    !! order of the polynomial
    REAL(DFP), INTENT(IN) :: alpha
    !! first Jacobi parameter, `1 + alpha > 0`
    REAL(DFP), INTENT(IN) :: beta
    !! second Jacobi parameter, `1 + beta > 0`
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isMonic
    !! if true, the polynomial is monic; default is `.FALSE.`
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isOrthonormal
    !! if true, the polynomial has unit norm; default is `.FALSE.`
    TYPE(Jacobi1D_) :: ans
    !! the Jacobi polynomial
  END FUNCTION Jacobi1D1
END INTERFACE

INTERFACE Jacobi1D
  MODULE PROCEDURE Jacobi1D1
END INTERFACE Jacobi1D

PUBLIC :: Jacobi1D

!----------------------------------------------------------------------------
!                              Jacobi1D_Pointer@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-02
! summary: Creates a pointer to a Jacobi polynomial of order `n`
!
! Allocates a `Jacobi1D_` object of order `n` with parameters `alpha`
! and `beta`, and returns a pointer to it. The object also holds the
! polynomials of lower order that its recurrence needs.
!
! By default the polynomial is neither monic nor orthonormal.
! Set `isMonic` to get a leading coefficient of one.
! Set `isOrthonormal` to get unit norm.
!
! @note
! The caller owns the pointer. Call `Deallocate` on it and then
! `DEALLOCATE` the pointer when you no longer need it.
! @endnote
!
! Examples
!
! - [test 1](|classes|Jacobi1D/examples/Jacobi1D_Pointer_test_1.F90)
!
! See also: [[Jacobi1D1]]

INTERFACE
  MODULE FUNCTION Jacobi1D_Pointer1(varname, n, alpha, beta, &
    & isMonic, isOrthonormal) RESULT(ans)
    CHARACTER(LEN=*), INTENT(IN) :: varname
    !! name of the variable of the polynomial
    INTEGER(I4B), INTENT(IN) :: n
    !! order of the polynomial
    REAL(DFP), INTENT(IN) :: alpha
    !! first Jacobi parameter, `1 + alpha > 0`
    REAL(DFP), INTENT(IN) :: beta
    !! second Jacobi parameter, `1 + beta > 0`
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isMonic
    !! if true, the polynomial is monic; default is `.FALSE.`
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isOrthonormal
    !! if true, the polynomial has unit norm; default is `.FALSE.`
    CLASS(Jacobi1D_), POINTER :: ans
    !! pointer to the new Jacobi polynomial
  END FUNCTION Jacobi1D_Pointer1
END INTERFACE

INTERFACE Jacobi1D_Pointer
  MODULE PROCEDURE Jacobi1D_Pointer1
END INTERFACE Jacobi1D_Pointer

PUBLIC :: Jacobi1D_Pointer

!----------------------------------------------------------------------------
!                                                  Final@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Finalizer of `Jacobi1D_`
!
! Frees the data of `obj` when the compiler destroys it.
! It calls `Deallocate` on `obj`.

INTERFACE
  MODULE SUBROUTINE Orthopol_Final(obj)
    TYPE(Jacobi1D_), INTENT(INOUT) :: obj
    !! the polynomial to finalize
  END SUBROUTINE Orthopol_Final
END INTERFACE

!----------------------------------------------------------------------------
!                                                GetStringForUID@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns the string used to build the UID of the polynomial
!
! The string is `"P"`, then the order of the polynomial, then the
! name of its variable. For order 2 and variable `x` it is `"P2x"`.
!
! Examples
!
! - [test 1](|classes|Jacobi1D/examples/GetStringForUID_test_1.F90)

INTERFACE
  MODULE ELEMENTAL FUNCTION Orthopol_GetStringForUID(obj) RESULT(ans)
    CLASS(Jacobi1D_), INTENT(IN) :: obj
    !! the Jacobi polynomial
    TYPE(String) :: ans
    !! the string
  END FUNCTION Orthopol_GetStringForUID
END INTERFACE

!----------------------------------------------------------------------------
!                                                         Weight@GetMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-02
! summary: Evaluates the Jacobi weight function at `x`
!
! The weight depends on `alpha` and `beta` of `obj` and on `x`.
! The polynomials are orthogonal with respect to this weight on
! `[-1, 1]`.
!
! Changes:
!   - 2026-12-16: Fixed the weight; it multiplies the two factors
!
! Returns:
!   ans : REAL(DFP) - value of the weight at `x`
!
! Formula:
!   $$ w(x) = (1-x)^{\alpha} (1+x)^{\beta} $$
!
! Examples
!
! - [test 1](|classes|Jacobi1D/examples/Weight_test_1.F90)

INTERFACE
  MODULE ELEMENTAL FUNCTION Orthopol_Weight(obj, x) RESULT(ans)
    CLASS(Jacobi1D_), INTENT(IN) :: obj
    !! the Jacobi polynomial
    REAL(DFP), INTENT(IN) :: x
    !! point of evaluation
    REAL(DFP) :: ans
    !! value of the weight at `x`
  END FUNCTION Orthopol_Weight
END INTERFACE

!----------------------------------------------------------------------------
!                                               GetRecurrenceCoeff@GetMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-02
! summary: Returns the recurrence coefficients of the Jacobi polynomial
!
! Returns the first `n` coefficients of the three-term recurrence.
! Column 1 holds the alpha coefficients.
! Column 2 holds the beta coefficients.
! The values depend on `alpha` and `beta` of `obj`.
!
! Examples
!
! - [test 1](|classes|Jacobi1D/examples/GetRecurrenceCoeff_test_1.F90)
!
! See also: [[Orthopol_GetCoeffScale]]

INTERFACE
  MODULE PURE FUNCTION Orthopol_GetRecurrenceCoeff(obj, n) RESULT(ans)
    CLASS(Jacobi1D_), INTENT(IN) :: obj
    !! the Jacobi polynomial
    INTEGER(I4B), INTENT(IN) :: n
    !! number of coefficients
    REAL(DFP) :: ans(0:n - 1, 1:2)
    !! recurrence coefficients, one row per index `0` to `n - 1`
  END FUNCTION Orthopol_GetRecurrenceCoeff
END INTERFACE

!----------------------------------------------------------------------------
!                                                  GetCoeffScale@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns the recurrence coefficients and scale factors
!
! Returns the data needed to build the polynomial from its
! recurrence. `coeff` holds the first `n` recurrence coefficients, as
! returned by [[Orthopol_GetRecurrenceCoeff]]. `scale` holds the
! matching scale factors.
!
! The scale factors depend on `isMonic` and `isOrthonormal`.
! Both default to `.FALSE.`.
!
! 1. If `isOrthonormal` is true, the scale gives unit norm.
! 2. Otherwise, if `isMonic` is true, all scale factors are one.
! 3. Otherwise, the scale gives the standard Jacobi polynomial.
!
! Examples
!
! - [test 1](|classes|Jacobi1D/examples/GetCoeffScale_test_1.F90)

INTERFACE
  MODULE PURE SUBROUTINE Orthopol_GetCoeffScale(obj, n, coeff, scale, &
    & isMonic, isOrthonormal)
    CLASS(Jacobi1D_), INTENT(IN) :: obj
    !! the Jacobi polynomial
    INTEGER(I4B), INTENT(IN) :: n
    !! number of rows to compute
    REAL(DFP), INTENT(OUT) :: coeff(0:, 1:)
    !! recurrence coefficients, size `0:n-1` by 2
    REAL(DFP), INTENT(OUT) :: scale(0:, 1:)
    !! scale factors, size `0:n-1` by 2
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isMonic
    !! if true, the polynomial is monic; default is `.FALSE.`
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isOrthonormal
    !! if true, the polynomial has unit norm; default is `.FALSE.`
  END SUBROUTINE Orthopol_GetCoeffScale
END INTERFACE

!----------------------------------------------------------------------------
!                                                         Zeros@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-02
! summary: Returns the zeros of the Jacobi polynomial
!
! Returns the zeros of the polynomial of the order of `obj`.
! The zeros lie in `(-1, 1)`.
!
! Examples
!
! - [test 1](|classes|Jacobi1D/examples/Zeros_test_1.F90)
!
! See also: [[Orthopol_GaussQuadrature]]

INTERFACE
  MODULE FUNCTION Orthopol_Zeros(obj) RESULT(ans)
    CLASS(Jacobi1D_), INTENT(IN) :: obj
    !! the Jacobi polynomial
    REAL(DFP), ALLOCATABLE :: ans(:)
    !! the zeros, one per order
  END FUNCTION Orthopol_Zeros
END INTERFACE

!----------------------------------------------------------------------------
!                                                GaussQuadrature@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-03
! summary: Returns Gauss quadrature points and weights
!
! Returns the Gauss-Jacobi rule of `obj`. The rule has one point for
! each unit of the order of `obj`. The points are the zeros of the
! polynomial.
!
! Examples
!
! - [test 1](|classes|Jacobi1D/examples/GaussQuadrature_test_1.F90)
!
! See also: [[Orthopol_Zeros]]

INTERFACE
  MODULE FUNCTION Orthopol_GaussQuadrature(obj) RESULT(ans)
    CLASS(Jacobi1D_), INTENT(IN) :: obj
    !! the Jacobi polynomial
    REAL(DFP), ALLOCATABLE :: ans(:, :)
    !! column 1 holds the points, column 2 holds the weights
  END FUNCTION Orthopol_GaussQuadrature
END INTERFACE

!----------------------------------------------------------------------------
!                                          GaussRadauQuadrature@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 3 Aug 2022
! summary: Returns Gauss-Radau quadrature points and weights
!
! Returns the Gauss-Radau rule of `obj`. One end point of `[-1, 1]` is
! a node of the rule. The argument `a` picks that end point.
!
! The rule has `n + 1` points, where `n` is the order of `obj`.
! The weight function is `(1-x)^alpha (1+x)^beta`.
!
! @note
! `a` must be `-1.0` or `1.0`.
! @endnote
!
! Examples
!
! - [test 1](|classes|Jacobi1D/examples/GaussRadauQuadrature_test_1.F90)
!
! See also: [[Orthopol_GaussQuadrature]],
! [[Orthopol_GaussLobattoQuadrature]]

INTERFACE
  MODULE FUNCTION Orthopol_GaussRadauQuadrature(obj, a) RESULT(ans)
    CLASS(Jacobi1D_), INTENT(IN) :: obj
    !! the Jacobi polynomial
    REAL(DFP), INTENT(IN) :: a
    !! the end point that is a node, either `-1.0` or `1.0`
    REAL(DFP), ALLOCATABLE :: ans(:, :)
    !! size `n + 1` by 2, column 1 holds the points and column 2
    !! holds the weights
  END FUNCTION Orthopol_GaussRadauQuadrature
END INTERFACE

!----------------------------------------------------------------------------
!                                          GaussLobattoQuadrature@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 3 Aug 2022
! summary: Returns Gauss-Lobatto quadrature points and weights
!
! Returns the Gauss-Lobatto rule of `obj`. Both end points of `[-1, 1]`
! are nodes of the rule.
!
! The rule has `n + 2` points, where `n` is the order of `obj`.
! The weight function is `(1-x)^alpha (1+x)^beta`.
!
! Examples
!
! - [test 1](|classes|Jacobi1D/examples/GaussLobattoQuadrature_test_1.F90)
!
! See also: [[Orthopol_GaussQuadrature]],
! [[Orthopol_GaussRadauQuadrature]]

INTERFACE
  MODULE FUNCTION Orthopol_GaussLobattoQuadrature(obj) RESULT(ans)
    CLASS(Jacobi1D_), INTENT(IN) :: obj
    !! the Jacobi polynomial
    REAL(DFP), ALLOCATABLE :: ans(:, :)
    !! size `n + 2` by 2, column 1 holds the points and column 2
    !! holds the weights
  END FUNCTION Orthopol_GaussLobattoQuadrature
END INTERFACE

!----------------------------------------------------------------------------
!                                              BasisEvalGradient@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Evaluates the gradient of all basis at one point
!
! Returns the derivatives of the Jacobi polynomials of order 0 to `n`
! at the point `x`. Here `n` is the order of `obj`.
!
! At `x = 1` and `x = -1` the routine uses closed formulas.
! At other points it uses the recurrence data in `coeff` and `scale`.
!
! Get `coeff` and `scale` from [[Orthopol_GetCoeffScale]].
!
! Changes:
!   - 2026-12-15: Removed the argument `n`; the order of `obj` is used
!
! Examples
!
! - [test 1](|classes|Jacobi1D/examples/BasisEvalGradientScalar_test_1.F90)
!
! See also: [[Orthopol_BasisEvalGradientVector]]

INTERFACE
  MODULE PURE FUNCTION Orthopol_BasisEvalGradientScalar(obj, x, &
    & coeff, scale) RESULT(ans)
    CLASS(Jacobi1D_), INTENT(IN) :: obj
    !! the Jacobi polynomial; its order is `n`
    REAL(DFP), INTENT(IN) :: x
    !! the point at which to evaluate the gradient
    REAL(DFP), INTENT(IN) :: coeff(0:, 1:)
    !! recurrence coefficients from `GetCoeffScale`, rows `0:n`
    REAL(DFP), INTENT(IN) :: scale(0:, 1:)
    !! scale factors from `GetCoeffScale`
    REAL(DFP), ALLOCATABLE :: ans(:)
    !! size `n + 1`; `ans(i)` is the derivative of the polynomial of
    !! order `i - 1`
  END FUNCTION Orthopol_BasisEvalGradientScalar
END INTERFACE

!----------------------------------------------------------------------------
!                                             BasisEvalGradient@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Evaluates the gradient of all basis at several points
!
! Returns the derivatives of the Jacobi polynomials of order 0 to `n`
! at each point of `x`. Here `n` is the order of `obj`.
!
! The routine calls [[Orthopol_BasisEvalGradientScalar]] for each point.
! The points can include the end points `x = 1` and `x = -1`.
!
! Get `coeff` and `scale` from [[Orthopol_GetCoeffScale]].
!
! Changes:
!   - 2026-12-15: Removed the argument `n`; the order of `obj` is used
!   - 2026-12-16: Fixed the result when `x` contains an end point
!
! Examples
!
! - [test 1](|classes|Jacobi1D/examples/BasisEvalGradientVector_test_1.F90)
!
! See also: [[Orthopol_BasisEvalGradientScalar]]

INTERFACE
  MODULE PURE FUNCTION Orthopol_BasisEvalGradientVector(obj, x, &
    & coeff, scale) RESULT(ans)
    CLASS(Jacobi1D_), INTENT(IN) :: obj
    !! the Jacobi polynomial; its order is `n`
    REAL(DFP), INTENT(IN) :: x(:)
    !! the points at which to evaluate the gradient
    REAL(DFP), INTENT(IN) :: coeff(0:, 1:)
    !! recurrence coefficients from `GetCoeffScale`, rows `0:n`
    REAL(DFP), INTENT(IN) :: scale(0:, 1:)
    !! scale factors from `GetCoeffScale`
    REAL(DFP), ALLOCATABLE :: ans(:, :)
    !! size `SIZE(x)` by `n + 1`; `ans(i, j)` is the derivative of the
    !! polynomial of order `j - 1` at `x(i)`
  END FUNCTION Orthopol_BasisEvalGradientVector
END INTERFACE

!----------------------------------------------------------------------------
!                                                     SetParam@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-05
! summary: Sets the Jacobi parameters `alpha` and `beta`
!
! Stores `alpha` and `beta` in `obj`. The routine does not check them.
! Both should be greater than -1.
!
! @note
! The routine does not update the order or the recurrence data of
! `obj`.
! @endnote
!
! Examples
!
! - [test 1](|classes|Jacobi1D/examples/SetJacobiParam_test_1.F90)

INTERFACE
  MODULE PURE SUBROUTINE Orthopol_SetJacobiParam(obj, alpha, beta)
    CLASS(Jacobi1D_), INTENT(INOUT) :: obj
    !! the Jacobi polynomial
    REAL(DFP), INTENT(IN) :: alpha
    !! first Jacobi parameter, `1 + alpha > 0`
    REAL(DFP), INTENT(IN) :: beta
    !! second Jacobi parameter, `1 + beta > 0`
  END SUBROUTINE Orthopol_SetJacobiParam
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE Jacobi1D_Class
