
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

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-05
! summary: Space of Chebyshev polynomials of the first kind
!
! This module defines [[Chebyshev1Space1D_]], the space spanned by the
! Chebyshev polynomials of the first kind on `[-1, 1]`.
!
! Use [[Chebyshev1Space1D]] or [[Chebyshev1Space1D_Pointer]] to create
! an object.

MODULE Chebyshev1Space1D_Class
USE BaseType, ONLY: iface_1DFunction
USE String_Class, ONLY: String
USE GlobalData
USE AbstractOrthopolSpace1D_Class
IMPLICIT NONE
PRIVATE

!----------------------------------------------------------------------------
!                                                         Chebyshev1Space1D_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-03
! summary: Space of Chebyshev polynomials of the first kind
!
! `Chebyshev1Space1D_` is the space of Chebyshev polynomials of the first
! kind in one variable. It extends [[AbstractOrthopolSpace1D_]] and adds
! no components. All data lives in the parent type.
!
! The domain is `[-1, 1]`. The constructors set it.
!
! The type provides these methods.
!
! - Recurrence coefficients, zeros and quadrature points.
! - Values of the polynomials and of their gradients.
! - Discrete transforms.
!
!{!pages/Chebyshev1Space1D_.md!}

TYPE, EXTENDS(AbstractOrthopolSpace1D_) :: Chebyshev1Space1D_
CONTAINS
  PRIVATE
  FINAL :: Orthopol_Final
  !!
  !!
  !!
  PROCEDURE, PUBLIC, PASS(obj) :: GetRecurrenceCoeff => &
    & Orthopol_GetRecurrenceCoeff
  !! returns the recurrence coefficients for monic polynomials
  PROCEDURE, PUBLIC, PASS(obj) :: GetRecurrenceCoeff2 => &
    & Orthopol_GetRecurrenceCoeff2
  !! returns the recurrence coefficients for general case
  !! $P_{n+1}=(a_{n}x+b_{n}) P_{n}-c_{n}P_{n-1}$
  PROCEDURE, PUBLIC, PASS(obj) :: GetAlpha => &
    & Orthopol_GetAlpha
  !! Returns $\alpha_{n}$ for monic case
  PROCEDURE, PUBLIC, PASS(obj) :: GetBeta => &
    & Orthopol_GetBeta
  !! Returns $\beta_{n}$ for monic case
  PROCEDURE, PUBLIC, PASS(obj) :: GetLeadingCoeff => &
    & Orthopol_GetLeadingCoeff
  !! Returns the leading coefficient
  PROCEDURE, PUBLIC, PASS(obj) :: GetLeadingCoeffRatio => &
    & Orthopol_GetLeadingCoeffRatio
  !! Ratio of leading coefficient (n+1)/n
  PROCEDURE, PUBLIC, PASS(obj) :: GetNormSqr => &
    & Orthopol_GetNormSqr
  !! Returns the square of norm
  PROCEDURE, PUBLIC, PASS(obj) :: GetNormSqr2 => &
    & Orthopol_GetNormSqr2
  !! Returns the square of norm from order 0 to n
  PROCEDURE, PUBLIC, PASS(obj) :: GetNormSqrRatio => &
    & Orthopol_GetNormSqrRatio
  !! Returns the ratio of square of norm
  PROCEDURE, PUBLIC, PASS(obj) :: GetZeros => &
    & Orthopol_GetZeros
  !! Zeros of Chebyshev1 orthogonal polynomials
  PROCEDURE, PUBLIC, PASS(obj) :: GetQuadrature => &
    & Orthopol_GetQuadrature
  !! Quadrature points
  PROCEDURE, PRIVATE, PASS(obj) :: EvalAll1 => &
    & Orthopol_EvalAll1
  !! Evaluate polynomials of from order 0 to N at single point
  PROCEDURE, PRIVATE, PASS(obj) :: EvalAll2 => &
    & Orthopol_EvalAll2
  !! Evaluate polynomials of from order 0 to N at several point
  PROCEDURE, PRIVATE, PASS(obj) :: Eval1 => &
    & Orthopol_Eval1
  !! Evaluate polynomials of order n<N at single point
  PROCEDURE, PRIVATE, PASS(obj) :: Eval2 => &
    & Orthopol_Eval2
  !! Evaluate polynomials of order n<N at several points
  PROCEDURE, PRIVATE, PASS(obj) :: EvalSum1 => Orthopol_EvalSum1
  !! Evaluate the series or orthogonal expansion
  PROCEDURE, PRIVATE, PASS(obj) :: EvalSum2 => Orthopol_EvalSum2
  !! Evaluate the series or orthogonal expansion
  PROCEDURE, PRIVATE, PASS(obj) :: GradientEvalAll1 => &
    & Orthopol_GradientEvalAll1
  !! Evaluate Gradient of orthopol order n<N at a single point
  PROCEDURE, PRIVATE, PASS(obj) :: GradientEvalAll2 => &
    & Orthopol_GradientEvalAll2
  !! Evaluate Gradient of orthopol order n<N at several points
  PROCEDURE, PRIVATE, PASS(obj) :: GradientEval1 => &
    & Orthopol_GradientEval1
  !! Evaluate Gradient of orthopol order n<N at a single point
  PROCEDURE, PRIVATE, PASS(obj) :: GradientEval2 => &
    & Orthopol_GradientEval2
  !! Evaluate Gradient of orthopol order n<N at several points
  PROCEDURE, PRIVATE, PASS(obj) :: GradientEvalSum1 => &
    & Orthopol_GradientEvalSum1
  !! Evaluate the gradient of series of orthopol
  PROCEDURE, PRIVATE, PASS(obj) :: GradientEvalSum2 => &
    & Orthopol_GradientEvalSum2
  !! Evaluate the gradient of series of orthopol
  PROCEDURE, PRIVATE, PASS(obj) :: GradientEvalSum3 => &
    & Orthopol_GradientEvalSum3
  !! Evaluate the kth gradient of series of orthopol
  PROCEDURE, PRIVATE, PASS(obj) :: GradientEvalSum4 => &
    & Orthopol_GradientEvalSum4
  !! Evaluate the kth gradient of series of orthopol
  PROCEDURE, PRIVATE, PASS(obj) :: Transform1 => Orthopol_Transform1
  !! Orthogonal transform
  PROCEDURE, PRIVATE, PASS(obj) :: Transform2 => Orthopol_Transform2
  !! Orthogonal transform
  PROCEDURE, PRIVATE, PASS(obj) :: InvTransform1 => Orthopol_InvTransform1
  !! Inverse orthogonal transform
  PROCEDURE, PRIVATE, PASS(obj) :: InvTransform2 => Orthopol_InvTransform2
  !! Inverse orthogonal transform
  PROCEDURE, PRIVATE, PASS(obj) :: GradientCoeff => Orthopol_GradientCoeff
  !! Coefficient of Gradient
  PROCEDURE, PRIVATE, PASS(obj) :: DMatrix => Orthopol_DMatrix
  !! Differentiation matrix
END TYPE Chebyshev1Space1D_

PUBLIC :: Chebyshev1Space1D_

!----------------------------------------------------------------------------
!                                                  Chebyshev1Space1DPointer_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Pointer to a [[Chebyshev1Space1D_]] object
!
! This type wraps a pointer to `Chebyshev1Space1D_`. Use it to build
! arrays of pointers, because Fortran has no arrays of pointers.

TYPE :: Chebyshev1Space1DPointer_
  CLASS(Chebyshev1Space1D_), POINTER :: ptr => NULL()
  !! Pointer to the space, null by default
END TYPE Chebyshev1Space1DPointer_

PUBLIC :: Chebyshev1Space1DPointer_

!----------------------------------------------------------------------------
!                                                  Chebyshev1Space1D@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-04
! summary: Constructor for the space of Chebyshev polynomials
!
! This function returns a [[Chebyshev1Space1D_]] object. Its domain is
! `[-1, 1]`.
!
! Examples
!
! - [test 1](|classes|ChebyshevFirst1D/examples/Chebyshev1Space1D_test_1.F90)
!
! See also: [[Chebyshev1Space1D_Pointer1]]

INTERFACE
  MODULE FUNCTION Chebyshev1Space1D1() RESULT(ans)
    TYPE(Chebyshev1Space1D_) :: ans
    !! the space of Chebyshev polynomials of the first kind
  END FUNCTION Chebyshev1Space1D1
END INTERFACE

INTERFACE Chebyshev1Space1D
  MODULE PROCEDURE Chebyshev1Space1D1
END INTERFACE Chebyshev1Space1D

PUBLIC :: Chebyshev1Space1D

!----------------------------------------------------------------------------
!                                          Chebyshev1Space1D_Pointer@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-04
! summary: Pointer constructor for the space of Chebyshev polynomials
!
! This function allocates a [[Chebyshev1Space1D_]] object and returns a
! pointer to it. Its domain is `[-1, 1]`.
!
! @note
! The caller owns the returned object. Deallocate it when you no longer
! need it.
! @endnote
!
! Examples
!
! - [test 1](|classes|ChebyshevFirst1D/examples/Chebyshev1Space1D_Pointer_test_1.F90)
!
! See also: [[Chebyshev1Space1D1]]

INTERFACE
  MODULE FUNCTION Chebyshev1Space1D_Pointer1() RESULT(ans)
    CLASS(Chebyshev1Space1D_), POINTER :: ans
    !! pointer to the new space of Chebyshev polynomials
  END FUNCTION Chebyshev1Space1D_Pointer1
END INTERFACE

INTERFACE Chebyshev1Space1D_Pointer
  MODULE PROCEDURE Chebyshev1Space1D_Pointer1
END INTERFACE Chebyshev1Space1D_Pointer

PUBLIC :: Chebyshev1Space1D_Pointer

!----------------------------------------------------------------------------
!                                                              Final@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-04
! summary: Finalizer of [[Chebyshev1Space1D_]]
!
! The compiler calls this routine when an object goes out of scope.
! It also calls it when you deallocate the object. The routine releases
! the memory held by the object.

INTERFACE
  MODULE SUBROUTINE Orthopol_Final(obj)
    TYPE(Chebyshev1Space1D_), INTENT(INOUT) :: obj
    !! the space to finalize
  END SUBROUTINE Orthopol_Final
END INTERFACE

!----------------------------------------------------------------------------
!                                                 GetRecurrenceCoeff@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-17
! summary: Returns the recurrence coefficients of monic polynomials
!
! This function returns the first `n` recurrence coefficients of the
! monic Chebyshev polynomials of the first kind.
!
! Column 1 holds `alpha`, which is zero for every row. Column 2 holds
! `beta`. Row 0 of `beta` is `pi`, row 1 is 0.5 and the other rows are
! 0.25.
!
! Examples
!
! - [test 2](|classes|ChebyshevFirst1D/examples/GetRecurrenceCoeff_test_2.F90)
!
! See also: [[Orthopol_GetRecurrenceCoeff2]]

INTERFACE
  MODULE PURE FUNCTION Orthopol_GetRecurrenceCoeff(obj, n) RESULT(ans)
    CLASS(Chebyshev1Space1D_), INTENT(IN) :: obj
    !! the space of Chebyshev polynomials
    INTEGER(I4B), INTENT(IN) :: n
    !! number of rows to return
    REAL(DFP) :: ans(0:n - 1, 1:2)
    !! recurrence coefficients, rows `0:n-1`.
    !! Column 1 is `alpha` and column 2 is `beta`
  END FUNCTION Orthopol_GetRecurrenceCoeff
END INTERFACE

!----------------------------------------------------------------------------
!                                                GetRecurrenceCoeff2@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-17
! summary: Returns the three-term recurrence coefficients
!
! This function returns the first `n` coefficients of the recurrence
!
! $$ T_{k+1} = (a_k x + b_k) T_k - c_k T_{k-1} $$
!
! for the Chebyshev polynomials `T_k` of the first kind.
!
! Here `a_0` is 1 and `a_k` is 2 for `k > 0`. Every `b_k` is 0.
! Every `c_k` is 1.
!
! If `n` is zero or negative, the result has no rows.
!
! Examples
!
! - [test 1](|classes|ChebyshevFirst1D/examples/GetRecurrenceCoeff2_test_1.F90)
!
! See also: [[Orthopol_GetRecurrenceCoeff]]

INTERFACE
  MODULE PURE FUNCTION Orthopol_GetRecurrenceCoeff2(obj, n) RESULT(ans)
    CLASS(Chebyshev1Space1D_), INTENT(IN) :: obj
    !! the space of Chebyshev polynomials
    INTEGER(I4B), INTENT(IN) :: n
    !! number of rows to return
    REAL(DFP) :: ans(0:n - 1, 1:3)
    !! coefficients, rows `0:n-1`.
    !! Column 1 is `a`, column 2 is `b` and column 3 is `c`
  END FUNCTION Orthopol_GetRecurrenceCoeff2
END INTERFACE

!----------------------------------------------------------------------------
!                                                           GetAlpha@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-17
! summary: Returns the recurrence coefficient alpha of monic polynomials
!
! This function returns `alpha` for the monic Chebyshev polynomial of
! degree `n`. The value is always zero.
!
! Examples
!
! - [test 1](|classes|ChebyshevFirst1D/examples/GetAlpha_test_1.F90)
!
! See also: [[Orthopol_GetBeta]]

INTERFACE
  MODULE PURE FUNCTION Orthopol_GetAlpha(obj, n) RESULT(ans)
    CLASS(Chebyshev1Space1D_), INTENT(IN) :: obj
    !! the space of Chebyshev polynomials
    INTEGER(I4B), INTENT(IN) :: n
    !! index of the coefficient, `n >= 0`
    REAL(DFP) :: ans
    !! the coefficient `alpha`, always zero
  END FUNCTION Orthopol_GetAlpha
END INTERFACE

!----------------------------------------------------------------------------
!                                                           GetBeta@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-17
! summary: Returns the recurrence coefficient beta of monic polynomials
!
! This function returns `beta` for the monic Chebyshev polynomial of
! degree `n`.
!
! The value is `pi` for `n = 0` and 0.5 for `n = 1`. For larger `n` it
! is 0.25.
!
! Examples
!
! - [test 1](|classes|ChebyshevFirst1D/examples/GetBeta_test_1.F90)
!
! See also: [[Orthopol_GetAlpha]]

INTERFACE
  MODULE PURE FUNCTION Orthopol_GetBeta(obj, n) RESULT(ans)
    CLASS(Chebyshev1Space1D_), INTENT(IN) :: obj
    !! the space of Chebyshev polynomials
    INTEGER(I4B), INTENT(IN) :: n
    !! index of the coefficient, `n >= 0`
    REAL(DFP) :: ans
    !! the coefficient `beta`
  END FUNCTION Orthopol_GetBeta
END INTERFACE

!----------------------------------------------------------------------------
!                                                   GetLeadingCoeff@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-17
! summary: Returns the leading coefficient of the polynomial of degree n
!
! This function returns the coefficient of `x^n` in the Chebyshev
! polynomial of the first kind of degree `n`.
!
! The value is 1 for `n = 0` and `2^(n-1)` for `n > 0`.
!
! Examples
!
! - [test 1](|classes|ChebyshevFirst1D/examples/GetLeadingCoeff_test_1.F90)
!
! See also: [[Orthopol_GetLeadingCoeffRatio]]

INTERFACE
  MODULE PURE FUNCTION Orthopol_GetLeadingCoeff(obj, n) RESULT(ans)
    CLASS(Chebyshev1Space1D_), INTENT(IN) :: obj
    !! the space of Chebyshev polynomials
    INTEGER(I4B), INTENT(IN) :: n
    !! degree of the polynomial, `n >= 0`
    REAL(DFP) :: ans
    !! the leading coefficient
  END FUNCTION Orthopol_GetLeadingCoeff
END INTERFACE

!----------------------------------------------------------------------------
!                                               GetLeadingCoeffRatio@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-17
! summary: Returns the ratio of leading coefficients of degree n+1 and n
!
! This function returns the leading coefficient of the polynomial of
! degree `n+1` divided by that of degree `n`.
!
! The value is 1 for `n = 0` and 2 for `n > 0`.
!
! Examples
!
! - [test 1](|classes|ChebyshevFirst1D/examples/GetLeadingCoeffRatio_test_1.F90)
!
! See also: [[Orthopol_GetLeadingCoeff]]

INTERFACE
  MODULE PURE FUNCTION Orthopol_GetLeadingCoeffRatio(obj, n) RESULT(ans)
    CLASS(Chebyshev1Space1D_), INTENT(IN) :: obj
    !! the space of Chebyshev polynomials
    INTEGER(I4B), INTENT(IN) :: n
    !! degree of the lower polynomial, `n >= 0`
    REAL(DFP) :: ans
    !! the ratio of the leading coefficients
  END FUNCTION Orthopol_GetLeadingCoeffRatio
END INTERFACE

!----------------------------------------------------------------------------
!                                                        GetNormSqr@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-17
! summary: Returns the squared norm of the polynomial of degree n
!
! This function returns the squared norm of the Chebyshev polynomial of
! the first kind of degree `n`. The weight is `1/sqrt(1-x^2)`.
!
! The value is `pi` for `n = 0` and `pi/2` for `n > 0`.
!
! Examples
!
! - [test 1](|classes|ChebyshevFirst1D/examples/GetNormSqr_test_1.F90)
!
! See also: [[Orthopol_GetNormSqr2]], [[Orthopol_GetNormSqrRatio]]

INTERFACE
  MODULE PURE FUNCTION Orthopol_GetNormSqr(obj, n) RESULT(ans)
    CLASS(Chebyshev1Space1D_), INTENT(IN) :: obj
    !! the space of Chebyshev polynomials
    INTEGER(I4B), INTENT(IN) :: n
    !! degree of the polynomial, `n >= 0`
    REAL(DFP) :: ans
    !! the squared norm
  END FUNCTION Orthopol_GetNormSqr
END INTERFACE

!----------------------------------------------------------------------------
!                                                        GetNormSqr2@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-17
! summary: Returns the squared norms of the polynomials of degree 0 to n
!
! This function returns the squared norms for all degrees from 0 to `n`.
! The weight is `1/sqrt(1-x^2)`.
!
! Entry 0 is `pi`. Every other entry is `pi/2`.
!
! Examples
!
! - [test 1](|classes|ChebyshevFirst1D/examples/GetNormSqr2_test_1.F90)
!
! See also: [[Orthopol_GetNormSqr]]

INTERFACE
  MODULE PURE FUNCTION Orthopol_GetNormSqr2(obj, n) RESULT(ans)
    CLASS(Chebyshev1Space1D_), INTENT(IN) :: obj
    !! the space of Chebyshev polynomials
    INTEGER(I4B), INTENT(IN) :: n
    !! highest degree, `n >= 0`
    REAL(DFP) :: ans(0:n)
    !! squared norms, entry `k` belongs to degree `k`
  END FUNCTION Orthopol_GetNormSqr2
END INTERFACE

!----------------------------------------------------------------------------
!                                                   GetNormSqrRatio@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-17
! summary: Returns the ratio of squared norms of degree n+1 and n
!
! This function returns the squared norm of the polynomial of degree
! `n+1` divided by that of degree `n`.
!
! The value is 0.5 for `n = 0` and 1 for `n > 0`.
!
! Examples
!
! - [test 1](|classes|ChebyshevFirst1D/examples/GetNormSqrRatio_test_1.F90)
!
! See also: [[Orthopol_GetNormSqr]]

INTERFACE
  MODULE PURE FUNCTION Orthopol_GetNormSqrRatio(obj, n) RESULT(ans)
    CLASS(Chebyshev1Space1D_), INTENT(IN) :: obj
    !! the space of Chebyshev polynomials
    INTEGER(I4B), INTENT(IN) :: n
    !! degree of the lower polynomial, `n >= 0`
    REAL(DFP) :: ans
    !! the ratio of the squared norms
  END FUNCTION Orthopol_GetNormSqrRatio
END INTERFACE

!----------------------------------------------------------------------------
!                                                          GetZeros@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-17
! summary: Returns the zeros of the polynomial of degree n
!
! This function returns the `n` zeros of the Chebyshev polynomial of
! the first kind of degree `n`.
!
! The zeros lie in `(-1, 1)`. They run in increasing order.
!
! Examples
!
! - [test 1](|classes|ChebyshevFirst1D/examples/GetZeros_test_1.F90)
!
! See also: [[Orthopol_GetQuadrature]]

INTERFACE
  MODULE FUNCTION Orthopol_GetZeros(obj, n) RESULT(ans)
    CLASS(Chebyshev1Space1D_), INTENT(IN) :: obj
    !! the space of Chebyshev polynomials
    INTEGER(I4B), INTENT(IN) :: n
    !! degree of the polynomial, `n >= 1`
    REAL(DFP) :: ans(n)
    !! the zeros
  END FUNCTION Orthopol_GetZeros
END INTERFACE

!----------------------------------------------------------------------------
!                                                     GetQuadrature@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-17
! summary: Returns the quadrature points and weights
!
! This function returns `n` points and weights of a quadrature rule on
! `[-1, 1]`. The weight function is `1/sqrt(1-x^2)`.
!
! The argument `quadType` selects the rule. It is one of `qp%Gauss`,
! `qp%GaussRadauLeft`, `qp%GaussRadauRight` and `qp%GaussLobatto`.
! The value `qp%GaussRadau` selects the left Radau rule.
!
! If `quadType` is not supported, the function writes an error message
! and returns zeros.
!
! Examples
!
! - [test 1](|classes|ChebyshevFirst1D/examples/GetQuadrature_test_1.F90)
!
! See also: [[Orthopol_GetZeros]]

INTERFACE
  MODULE FUNCTION Orthopol_GetQuadrature(obj, n, quadType) RESULT(ans)
    CLASS(Chebyshev1Space1D_), INTENT(IN) :: obj
    !! the space of Chebyshev polynomials
    INTEGER(I4B), INTENT(IN) :: n
    !! number of points
    INTEGER(I4B), INTENT(IN) :: quadType
    !! type of the rule, for example `qp%Gauss` or `qp%GaussLobatto`
    REAL(DFP) :: ans(n, 2)
    !! column 1 holds the points and column 2 holds the weights
  END FUNCTION Orthopol_GetQuadrature
END INTERFACE

!----------------------------------------------------------------------------
!                                                          EvalAll@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-17
! summary: Evaluates the polynomials of degree 0 to n at one point
!
! This function returns the Chebyshev polynomials `T_0(x)` to `T_n(x)`
! of the first kind at the point `x`.
!
! If `x` is a vector, use [[Orthopol_EvalAll2]].
!
! Examples
!
! - [test 1](|classes|ChebyshevFirst1D/examples/EvalAll_test_1.F90)
!
! See also: [[Orthopol_EvalAll2]], [[Orthopol_Eval1]]

INTERFACE
  MODULE PURE FUNCTION Orthopol_EvalAll1(obj, n, x) RESULT(ans)
    CLASS(Chebyshev1Space1D_), INTENT(IN) :: obj
    !! the space of Chebyshev polynomials
    INTEGER(I4B), INTENT(IN) :: n
    !! highest degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: x
    !! point of evaluation
    REAL(DFP) :: ans(n + 1)
    !! values of `T_0(x)` to `T_n(x)`, in this order
  END FUNCTION Orthopol_EvalAll1
END INTERFACE

!----------------------------------------------------------------------------
!                                                          EvalAll@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-17
! summary: Evaluates the polynomials of degree 0 to n at several points
!
! This function returns the Chebyshev polynomials `T_0` to `T_n` of the
! first kind at every point in `x`.
!
! @warning
! The current implementation of this function is empty. It does not set
! `ans`.
! @endwarning
!
! Examples
!
! - [test 1](|classes|ChebyshevFirst1D/examples/EvalAll_test_1.F90)
!
! See also: [[Orthopol_EvalAll1]], [[Orthopol_Eval2]]

INTERFACE
  MODULE PURE FUNCTION Orthopol_EvalAll2(obj, n, x) RESULT(ans)
    CLASS(Chebyshev1Space1D_), INTENT(IN) :: obj
    !! the space of Chebyshev polynomials
    INTEGER(I4B), INTENT(IN) :: n
    !! highest degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: x(:)
    !! points of evaluation
    REAL(DFP) :: ans(SIZE(x), n + 1)
    !! `ans(i, k + 1)` is `T_k(x(i))`
  END FUNCTION Orthopol_EvalAll2
END INTERFACE

!----------------------------------------------------------------------------
!                                                          Eval@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-17
! summary: Evaluates the polynomial of degree n at one point
!
! This function returns the Chebyshev polynomial `T_n(x)` of the first
! kind.
!
! Examples
!
! - [test 1](|classes|ChebyshevFirst1D/examples/Eval_test_1.F90)
!
! See also: [[Orthopol_Eval2]], [[Orthopol_EvalAll1]]

INTERFACE
  MODULE PURE FUNCTION Orthopol_Eval1(obj, n, x) RESULT(ans)
    CLASS(Chebyshev1Space1D_), INTENT(IN) :: obj
    !! the space of Chebyshev polynomials
    INTEGER(I4B), INTENT(IN) :: n
    !! degree of the polynomial, `n >= 0`
    REAL(DFP), INTENT(IN) :: x
    !! point of evaluation
    REAL(DFP) :: ans
    !! value of `T_n(x)`
  END FUNCTION Orthopol_Eval1
END INTERFACE

!----------------------------------------------------------------------------
!                                                          Eval@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-17
! summary: Evaluates the polynomial of degree n at several points
!
! This function returns the Chebyshev polynomial `T_n` of the first
! kind at every point in `x`.
!
! Examples
!
! - [test 1](|classes|ChebyshevFirst1D/examples/Eval_test_1.F90)
!
! See also: [[Orthopol_Eval1]], [[Orthopol_EvalAll2]]

INTERFACE
  MODULE PURE FUNCTION Orthopol_Eval2(obj, n, x) RESULT(ans)
    CLASS(Chebyshev1Space1D_), INTENT(IN) :: obj
    !! the space of Chebyshev polynomials
    INTEGER(I4B), INTENT(IN) :: n
    !! degree of the polynomial, `n >= 0`
    REAL(DFP), INTENT(IN) :: x(:)
    !! points of evaluation
    REAL(DFP) :: ans(SIZE(x))
    !! `ans(i)` is `T_n(x(i))`
  END FUNCTION Orthopol_Eval2
END INTERFACE

!----------------------------------------------------------------------------
!                                                          EvalSum@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-17
! summary: Evaluates a Chebyshev series at one point
!
! This function returns the value at `x` of the finite series of
! Chebyshev polynomials of the first kind.
!
! Formula:
!   $$ ans = \sum_{k=0}^{n} coeff_k T_k(x) $$
!
! Examples
!
! - [test 1](|classes|ChebyshevFirst1D/examples/EvalSum_test_1.F90)
!
! See also: [[Orthopol_EvalSum2]]

INTERFACE
  MODULE PURE FUNCTION Orthopol_EvalSum1(obj, n, x, coeff) RESULT(ans)
    CLASS(Chebyshev1Space1D_), INTENT(IN) :: obj
    !! the space of Chebyshev polynomials
    INTEGER(I4B), INTENT(IN) :: n
    !! highest degree of the series, `n >= 0`
    REAL(DFP), INTENT(IN) :: x
    !! point of evaluation
    REAL(DFP), INTENT(IN) :: coeff(0:n)
    !! coefficients of the series, `coeff(k)` multiplies `T_k`
    REAL(DFP) :: ans
    !! value of the series at `x`
  END FUNCTION Orthopol_EvalSum1
END INTERFACE

!----------------------------------------------------------------------------
!                                                          EvalSum@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-17
! summary: Evaluates a Chebyshev series at several points
!
! This function returns the values at every point in `x` of the finite
! series of Chebyshev polynomials of the first kind.
!
! Formula:
!   $$ ans_i = \sum_{k=0}^{n} coeff_k T_k(x_i) $$
!
! Examples
!
! - [test 1](|classes|ChebyshevFirst1D/examples/EvalSum_test_1.F90)
!
! See also: [[Orthopol_EvalSum1]]

INTERFACE
  MODULE PURE FUNCTION Orthopol_EvalSum2(obj, n, x, coeff) RESULT(ans)
    CLASS(Chebyshev1Space1D_), INTENT(IN) :: obj
    !! the space of Chebyshev polynomials
    INTEGER(I4B), INTENT(IN) :: n
    !! highest degree of the series, `n >= 0`
    REAL(DFP), INTENT(IN) :: x(:)
    !! points of evaluation
    REAL(DFP), INTENT(IN) :: coeff(0:n)
    !! coefficients of the series, `coeff(k)` multiplies `T_k`
    REAL(DFP) :: ans(SIZE(x))
    !! `ans(i)` is the value of the series at `x(i)`
  END FUNCTION Orthopol_EvalSum2
END INTERFACE

!----------------------------------------------------------------------------
!                                                   GradientEvalAll@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-17
! summary: Evaluates the derivatives of the polynomials 0 to n at a point
!
! This function returns the derivatives `T_0'(x)` to `T_n'(x)` of the
! Chebyshev polynomials of the first kind at the point `x`.
!
! Examples
!
! - [test 1](|classes|ChebyshevFirst1D/examples/GradientEvalAll_test_1.F90)
!
! See also: [[Orthopol_GradientEvalAll2]], [[Orthopol_GradientEval1]]

INTERFACE
  MODULE PURE FUNCTION Orthopol_GradientEvalAll1(obj, n, x) RESULT(ans)
    CLASS(Chebyshev1Space1D_), INTENT(IN) :: obj
    !! the space of Chebyshev polynomials
    INTEGER(I4B), INTENT(IN) :: n
    !! highest degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: x
    !! point of evaluation
    REAL(DFP) :: ans(n + 1)
    !! values of `T_0'(x)` to `T_n'(x)`, in this order
  END FUNCTION Orthopol_GradientEvalAll1
END INTERFACE

!----------------------------------------------------------------------------
!                                                    GradientEvalAll@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-17
! summary: Evaluates the derivatives of the polynomials 0 to n at points
!
! This function returns the derivatives `T_0'` to `T_n'` of the
! Chebyshev polynomials of the first kind at every point in `x`.
!
! Examples
!
! - [test 1](|classes|ChebyshevFirst1D/examples/GradientEvalAll_test_1.F90)
!
! See also: [[Orthopol_GradientEvalAll1]], [[Orthopol_GradientEval2]]

INTERFACE
  MODULE PURE FUNCTION Orthopol_GradientEvalAll2(obj, n, x) RESULT(ans)
    CLASS(Chebyshev1Space1D_), INTENT(IN) :: obj
    !! the space of Chebyshev polynomials
    INTEGER(I4B), INTENT(IN) :: n
    !! highest degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: x(:)
    !! points of evaluation
    REAL(DFP) :: ans(SIZE(x), n + 1)
    !! `ans(i, k + 1)` is `T_k'(x(i))`
  END FUNCTION Orthopol_GradientEvalAll2
END INTERFACE

!----------------------------------------------------------------------------
!                                                      GradientEval@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-17
! summary: Evaluates the derivative of the polynomial of degree n
!
! This function returns the derivative `T_n'(x)` of the Chebyshev
! polynomial of the first kind at the point `x`.
!
! Examples
!
! - [test 1](|classes|ChebyshevFirst1D/examples/GradientEval_test_1.F90)
!
! See also: [[Orthopol_GradientEval2]], [[Orthopol_GradientEvalAll1]]

INTERFACE
  MODULE PURE FUNCTION Orthopol_GradientEval1(obj, n, x) RESULT(ans)
    CLASS(Chebyshev1Space1D_), INTENT(IN) :: obj
    !! the space of Chebyshev polynomials
    INTEGER(I4B), INTENT(IN) :: n
    !! degree of the polynomial, `n >= 0`
    REAL(DFP), INTENT(IN) :: x
    !! point of evaluation
    REAL(DFP) :: ans
    !! value of `T_n'(x)`
  END FUNCTION Orthopol_GradientEval1
END INTERFACE

!----------------------------------------------------------------------------
!                                                       GradientEval@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-17
! summary: Evaluates the derivative of the polynomial of degree n
!
! This function returns the derivative `T_n'` of the Chebyshev
! polynomial of the first kind at every point in `x`.
!
! Examples
!
! - [test 1](|classes|ChebyshevFirst1D/examples/GradientEval_test_1.F90)
!
! See also: [[Orthopol_GradientEval1]], [[Orthopol_GradientEvalAll2]]

INTERFACE
  MODULE PURE FUNCTION Orthopol_GradientEval2(obj, n, x) RESULT(ans)
    CLASS(Chebyshev1Space1D_), INTENT(IN) :: obj
    !! the space of Chebyshev polynomials
    INTEGER(I4B), INTENT(IN) :: n
    !! degree of the polynomial, `n >= 0`
    REAL(DFP), INTENT(IN) :: x(:)
    !! points of evaluation
    REAL(DFP) :: ans(SIZE(x))
    !! `ans(i)` is `T_n'(x(i))`
  END FUNCTION Orthopol_GradientEval2
END INTERFACE

!----------------------------------------------------------------------------
!                                                    GradientEvalSum@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-17
! summary: Evaluates the first derivative of a Chebyshev series at a point
!
! This function returns the first derivative of the sum of
! `coeff(j) * T_j` at the point `x`.
! Here `T_j` is the Chebyshev polynomial of the first kind.
! The sum runs from `j = 0` to `j = n`.
!
! Examples
!
! - [test 1](|classes|ChebyshevFirst1D/examples/GradientEvalSum_test_1.F90)
!
! See also: [[Orthopol_GradientEvalSum2]], [[Orthopol_GradientEvalSum3]]

INTERFACE
  MODULE PURE FUNCTION Orthopol_GradientEvalSum1(obj, n, x, coeff) RESULT(ans)
    CLASS(Chebyshev1Space1D_), INTENT(IN) :: obj
    !! the space of Chebyshev polynomials
    INTEGER(I4B), INTENT(IN) :: n
    !! highest degree of the series, `n >= 0`
    REAL(DFP), INTENT(IN) :: x
    !! point of evaluation
    REAL(DFP), INTENT(IN) :: coeff(0:n)
    !! coefficients of the series, `coeff(j)` multiplies `T_j`
    REAL(DFP) :: ans
    !! first derivative of the series at `x`
  END FUNCTION Orthopol_GradientEvalSum1
END INTERFACE

!----------------------------------------------------------------------------
!                                                    GradientEvalSum@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-17
! summary: Evaluates the first derivative of a Chebyshev series at points
!
! This function returns the first derivative of the sum of
! `coeff(j) * T_j` at every point in `x`.
! Here `T_j` is the Chebyshev polynomial of the first kind.
! The sum runs from `j = 0` to `j = n`.
!
! Examples
!
! - [test 1](|classes|ChebyshevFirst1D/examples/GradientEvalSum_test_1.F90)
!
! See also: [[Orthopol_GradientEvalSum1]], [[Orthopol_GradientEvalSum4]]

INTERFACE
  MODULE PURE FUNCTION Orthopol_GradientEvalSum2(obj, n, x, coeff) RESULT(ans)
    CLASS(Chebyshev1Space1D_), INTENT(IN) :: obj
    !! the space of Chebyshev polynomials
    INTEGER(I4B), INTENT(IN) :: n
    !! highest degree of the series, `n >= 0`
    REAL(DFP), INTENT(IN) :: x(:)
    !! points of evaluation
    REAL(DFP), INTENT(IN) :: coeff(0:n)
    !! coefficients of the series, `coeff(j)` multiplies `T_j`
    REAL(DFP) :: ans(SIZE(x))
    !! `ans(i)` is the first derivative of the series at `x(i)`
  END FUNCTION Orthopol_GradientEvalSum2
END INTERFACE

!----------------------------------------------------------------------------
!                                                    GradientEvalSum@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-17
! summary: Evaluates the kth derivative of a Chebyshev series at a point
!
! This function returns the `k`th derivative of the sum of
! `coeff(j) * T_j` at the point `x`.
! Here `T_j` is the Chebyshev polynomial of the first kind.
! The sum runs from `j = 0` to `j = n`.
!
! If `k = 0`, the result is the series itself.
! If `k > n`, the result is zero.
!
! @note
! Use `k >= 0`. The routine does not check `k`.
! @endnote
!
! Examples
!
! - [test 1](|classes|ChebyshevFirst1D/examples/GradientEvalSum_test_1.F90)
!
! See also: [[Orthopol_GradientEvalSum1]], [[Orthopol_GradientEvalSum4]]

INTERFACE
  MODULE PURE FUNCTION Orthopol_GradientEvalSum3(obj, n, x, coeff, k) &
    & RESULT(ans)
    CLASS(Chebyshev1Space1D_), INTENT(IN) :: obj
    !! the space of Chebyshev polynomials
    INTEGER(I4B), INTENT(IN) :: n
    !! highest degree of the series, `n >= 0`
    REAL(DFP), INTENT(IN) :: x
    !! point of evaluation
    REAL(DFP), INTENT(IN) :: coeff(0:n)
    !! coefficients of the series, `coeff(j)` multiplies `T_j`
    INTEGER(I4B), INTENT(IN) :: k
    !! order of the derivative, `k >= 0`
    REAL(DFP) :: ans
    !! `k`th derivative of the series at `x`
  END FUNCTION Orthopol_GradientEvalSum3
END INTERFACE

!----------------------------------------------------------------------------
!                                                    GradientEvalSum@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-17
! summary: Evaluates the kth derivative of a Chebyshev series at points
!
! This function returns the `k`th derivative of the sum of
! `coeff(j) * T_j` at every point in `x`.
! Here `T_j` is the Chebyshev polynomial of the first kind.
! The sum runs from `j = 0` to `j = n`.
!
! If `k = 0`, the result is the series itself.
! If `k > n`, the result is zero.
!
! @note
! Use `k >= 0`. The routine does not check `k`.
! @endnote
!
! Examples
!
! - [test 1](|classes|ChebyshevFirst1D/examples/GradientEvalSum_test_1.F90)
!
! See also: [[Orthopol_GradientEvalSum2]], [[Orthopol_GradientEvalSum3]]

INTERFACE
  MODULE PURE FUNCTION Orthopol_GradientEvalSum4(obj, n, x, coeff, k) &
    & RESULT(ans)
    CLASS(Chebyshev1Space1D_), INTENT(IN) :: obj
    !! the space of Chebyshev polynomials
    INTEGER(I4B), INTENT(IN) :: n
    !! highest degree of the series, `n >= 0`
    REAL(DFP), INTENT(IN) :: x(:)
    !! points of evaluation
    REAL(DFP), INTENT(IN) :: coeff(0:n)
    !! coefficients of the series, `coeff(j)` multiplies `T_j`
    INTEGER(I4B), INTENT(IN) :: k
    !! order of the derivative, `k >= 0`
    REAL(DFP) :: ans(SIZE(x))
    !! `ans(i)` is the `k`th derivative of the series at `x(i)`
  END FUNCTION Orthopol_GradientEvalSum4
END INTERFACE

!----------------------------------------------------------------------------
!                                                          Transform@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-13
! summary: Computes Chebyshev coefficients from values at quadrature points
!
! This function returns the coefficients of the degree `n` Chebyshev
! series that matches the sampled values `coeff` at the points `x`.
! Entry `j` of the result multiplies `T_j`.
!
! @note
! `coeff` holds function values at the points, not coefficients.
! @endnote
!
! Examples
!
! - [test 1](|classes|ChebyshevFirst1D/examples/Transform_test_1.F90)
!
! See also: [[Orthopol_Transform2]], [[Orthopol_InvTransform1]]

INTERFACE
  MODULE PURE FUNCTION Orthopol_Transform1(obj, n, coeff, x, w, quadType) &
    & RESULT(ans)
    CLASS(Chebyshev1Space1D_), INTENT(IN) :: obj
    !! the space of Chebyshev polynomials
    INTEGER(I4B), INTENT(IN) :: n
    !! highest degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: coeff(0:n)
    !! function values at the quadrature points
    REAL(DFP), INTENT(IN) :: x(0:n)
    !! quadrature points
    REAL(DFP), INTENT(IN) :: w(0:n)
    !! quadrature weights
    INTEGER(I4B), INTENT(IN) :: quadType
    !! quadrature type, for example `Gauss` or `GaussLobatto`.
    !! It must match the points `x`.
    REAL(DFP) :: ans(0:n)
    !! Chebyshev coefficients, `ans(j)` multiplies `T_j`
  END FUNCTION Orthopol_Transform1
END INTERFACE

!----------------------------------------------------------------------------
!                                                         Transform@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-13
! summary: Computes Chebyshev coefficients of a function
!
! This function returns the coefficients of the degree `n` Chebyshev
! series of the function `f` on the interval from `x1` to `x2`.
! Entry `j` of the result multiplies `T_j`.
!
! 1. It takes `n + 1` quadrature points of type `quadType` on `[-1, 1]`.
! 2. It maps the points to `[x1, x2]` and calls `f` at each one.
! 3. It transforms the sampled values into coefficients.
!
! The coefficients belong to the reference coordinate in `[-1, 1]`.
!
! Examples
!
! - [test 1](|classes|ChebyshevFirst1D/examples/Transform_test_1.F90)
!
! See also: [[Orthopol_Transform1]], [[Orthopol_InvTransform1]]

INTERFACE
  MODULE FUNCTION Orthopol_Transform2(obj, n, f, quadType, x1, x2) &
    RESULT(ans)
    CLASS(Chebyshev1Space1D_), INTENT(IN) :: obj
    !! the space of Chebyshev polynomials
    INTEGER(I4B), INTENT(IN) :: n
    !! highest degree, `n >= 0`
    PROCEDURE(iface_1DFunction), POINTER, INTENT(IN) :: f
    !! function of one variable; the pointer must point to a function
    INTEGER(I4B), INTENT(IN) :: quadType
    !! quadrature type, for example `Gauss` or `GaussLobatto`
    REAL(DFP), INTENT(IN) :: x1, x2
    !! end points of the interval
    REAL(DFP) :: ans(0:n)
    !! Chebyshev coefficients, `ans(j)` multiplies `T_j`
  END FUNCTION Orthopol_Transform2
END INTERFACE

!----------------------------------------------------------------------------
!                                                      InvTransform@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-13
! summary: Evaluates a Chebyshev series at a point
!
! This function returns the sum of `coeff(j) * T_j(x)` for `j = 0`
! to `j = n`.
! It undoes [[Orthopol_Transform1]].
!
! Examples
!
! - [test 1](|classes|ChebyshevFirst1D/examples/InvTransform_test_1.F90)
!
! See also: [[Orthopol_InvTransform2]], [[Orthopol_Transform1]]

INTERFACE
  MODULE PURE FUNCTION Orthopol_InvTransform1(obj, n, coeff, x) &
    RESULT(ans)
    CLASS(Chebyshev1Space1D_), INTENT(IN) :: obj
    !! the space of Chebyshev polynomials
    INTEGER(I4B), INTENT(IN) :: n
    !! highest degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: coeff(0:n)
    !! Chebyshev coefficients, `coeff(j)` multiplies `T_j`
    REAL(DFP), INTENT(IN) :: x
    !! point of evaluation
    REAL(DFP) :: ans
    !! value of the series at `x`
  END FUNCTION Orthopol_InvTransform1
END INTERFACE

!----------------------------------------------------------------------------
!                                                      InvTransform@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-13
! summary: Evaluates a Chebyshev series at several points
!
! This function returns the sum of `coeff(j) * T_j(x)` for `j = 0`
! to `j = n`, at every point in `x`.
! It undoes [[Orthopol_Transform1]].
!
! Examples
!
! - [test 1](|classes|ChebyshevFirst1D/examples/InvTransform_test_1.F90)
!
! See also: [[Orthopol_InvTransform1]], [[Orthopol_Transform1]]

INTERFACE
  MODULE PURE FUNCTION Orthopol_InvTransform2(obj, n, coeff, x) &
    & RESULT(ans)
    CLASS(Chebyshev1Space1D_), INTENT(IN) :: obj
    !! the space of Chebyshev polynomials
    INTEGER(I4B), INTENT(IN) :: n
    !! highest degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: coeff(0:n)
    !! Chebyshev coefficients, `coeff(j)` multiplies `T_j`
    REAL(DFP), INTENT(IN) :: x(:)
    !! points of evaluation
    REAL(DFP) :: ans(SIZE(x))
    !! `ans(i)` is the value of the series at `x(i)`
  END FUNCTION Orthopol_InvTransform2
END INTERFACE

!----------------------------------------------------------------------------
!                                                      GradientCoeff@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-13
! summary: Returns the Chebyshev coefficients of the derivative
!
! This function takes the coefficients of a Chebyshev series.
! It returns the coefficients of the first derivative of the series.
! Both use the same basis `T_0` to `T_n`.
!
! The last entry of the result is zero.
! The derivative has degree `n - 1`.
!
! See also: [[Orthopol_Transform1]], [[Orthopol_GradientEvalSum1]]

INTERFACE
  MODULE PURE FUNCTION Orthopol_GradientCoeff(obj, n, coeff) RESULT(ans)
    CLASS(Chebyshev1Space1D_), INTENT(IN) :: obj
    !! the space of Chebyshev polynomials
    INTEGER(I4B), INTENT(IN) :: n
    !! highest degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: coeff(0:n)
    !! Chebyshev coefficients, for example from [[Orthopol_Transform1]]
    REAL(DFP) :: ans(0:n)
    !! Chebyshev coefficients of the derivative
  END FUNCTION Orthopol_GradientCoeff
END INTERFACE

!----------------------------------------------------------------------------
!                                                            DMatrix@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-13
! summary: Returns the nodal first derivative matrix
!
! This function returns the matrix `D` that differentiates a polynomial
! of degree `n`. You pass the values of the polynomial at the `n + 1`
! quadrature points `x`.
! Multiplying `D` by the nodal values gives the nodal derivatives.
!
! Pass the points in the order the quadrature routine returns them.
! The function accepts `Gauss` and `GaussLobatto`.
! For any other `quadType`, the result is a zero matrix.
! For `n = 0`, the result is also a zero matrix.
!
! Formula:
!   $$f'(x_i)=\sum_{j=0}^{n}D_{ij} f(x_j)$$
!
! See also: [[Orthopol_GradientCoeff]]

INTERFACE
  MODULE PURE FUNCTION Orthopol_DMatrix(obj, n, x, quadType) RESULT(ans)
    CLASS(Chebyshev1Space1D_), INTENT(IN) :: obj
    !! the space of Chebyshev polynomials
    INTEGER(I4B), INTENT(IN) :: n
    !! degree of the interpolating polynomial, `n >= 0`
    REAL(DFP), INTENT(IN) :: x(0:n)
    !! quadrature points
    INTEGER(I4B), INTENT(IN) :: quadType
    !! quadrature type, `Gauss` or `GaussLobatto`.
    !! It must match the points `x`.
    REAL(DFP) :: ans(0:n, 0:n)
    !! derivative matrix, `ans(i, j)` is `D_ij`
  END FUNCTION Orthopol_DMatrix
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE Chebyshev1Space1D_Class
