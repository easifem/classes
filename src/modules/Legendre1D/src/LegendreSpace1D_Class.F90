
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
! date: 5 Aug 2022
! summary: Space of Legendre polynomial is defined

MODULE LegendreSpace1D_Class
USE BaseType, ONLY: iface_1DFunction
USE String_Class, ONLY: String
USE GlobalData
USE AbstractOrthopolSpace1D_Class
IMPLICIT NONE
PRIVATE

!----------------------------------------------------------------------------
!                                                         LegendreSpace1D_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-03
! summary: Space of Legendre polynomials on the interval [-1, 1]
!
! `LegendreSpace1D_` extends `AbstractOrthopolSpace1D_`. It holds no extra
! data. The type supplies the Legendre recurrence coefficients, norms,
! zeros and quadrature points.
!
! Use [[LegendreSpace1D]] or [[LegendreSpace1D_Pointer]] to create an
! object. Both set the domain to `[-1, 1]`.
!
! The finalizer `Orthopol_Final` releases the object when it goes out of
! scope.
!
!{!pages/LegendreSpace1D_.md!}

TYPE, EXTENDS(AbstractOrthopolSpace1D_) :: LegendreSpace1D_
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
  !! Zeros of Legendre orthogonal polynomials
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
END TYPE LegendreSpace1D_

PUBLIC :: LegendreSpace1D_

!----------------------------------------------------------------------------
!                                                  LegendreSpace1DPointer_
!----------------------------------------------------------------------------

TYPE :: LegendreSpace1DPointer_
  CLASS(LegendreSpace1D_), POINTER :: ptr => NULL()
END TYPE LegendreSpace1DPointer_

PUBLIC :: LegendreSpace1DPointer_

!----------------------------------------------------------------------------
!                                                  LegendreSpace1D@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-04
! summary: Returns a space of Legendre polynomials
!
! Creates a `LegendreSpace1D_` object. The domain of the space is
! `[-1, 1]`.
!
! Examples
!
! - [test 1](|classes|Legendre1D/examples/LegendreSpace1D_test_1.F90)
!
! See also: [[LegendreSpace1D_Pointer1]]

INTERFACE
  MODULE FUNCTION LegendreSpace1D1() RESULT(ans)
    TYPE(LegendreSpace1D_) :: ans
    !! Legendre space with domain `[-1, 1]`
  END FUNCTION LegendreSpace1D1
END INTERFACE

INTERFACE LegendreSpace1D
  MODULE PROCEDURE LegendreSpace1D1
END INTERFACE LegendreSpace1D

PUBLIC :: LegendreSpace1D

!----------------------------------------------------------------------------
!                                          LegendreSpace1D_Pointer@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-04
! summary: Returns a pointer to a new space of Legendre polynomials
!
! Allocates a `LegendreSpace1D_` object and returns a pointer to it. The
! domain of the space is `[-1, 1]`.
!
! @note
! The caller owns the object. Deallocate the pointer when it is no longer
! needed.
! @endnote
!
! Examples
!
! - [test 1](|classes|Legendre1D/examples/LegendreSpace1D_Pointer_test_1.F90)
!
! See also: [[LegendreSpace1D1]]

INTERFACE
  MODULE FUNCTION LegendreSpace1D_Pointer1() RESULT(ans)
    CLASS(LegendreSpace1D_), POINTER :: ans
    !! pointer to the new Legendre space with domain `[-1, 1]`
  END FUNCTION LegendreSpace1D_Pointer1
END INTERFACE

INTERFACE LegendreSpace1D_Pointer
  MODULE PROCEDURE LegendreSpace1D_Pointer1
END INTERFACE LegendreSpace1D_Pointer

PUBLIC :: LegendreSpace1D_Pointer

!----------------------------------------------------------------------------
!                                                              Final@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-04
! summary: Finalizer for the Legendre space
!
! Releases the data held by `obj`. The compiler calls it when the object
! goes out of scope or you deallocate it.

INTERFACE
  MODULE SUBROUTINE Orthopol_Final(obj)
    TYPE(LegendreSpace1D_), INTENT(INOUT) :: obj
    !! Legendre space to finalize
  END SUBROUTINE Orthopol_Final
END INTERFACE

!----------------------------------------------------------------------------
!                                                 GetRecurrenceCoeff@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-17
! summary: Returns the recurrence coefficients of monic Legendre polynomials
!
! Returns `n` pairs of coefficients $\alpha_j$ and $\beta_j$. They
! define the three term recurrence of the monic Legendre polynomials
! $\pi_j$. A monic polynomial has leading coefficient one.
!
! $$ \pi_{j+1} = (x - \alpha_j) \pi_j - \beta_j \pi_{j-1} $$
!
! The first column of `ans` holds $\alpha_j$. The second column holds
! $\beta_j$. Rows start at index `0`.
!
! Formula:
!   $$ \alpha_j = 0, \quad \beta_0 = 2, \quad
!   \beta_j = \frac{j^2}{4j^2-1} \;\; (j \ge 1) $$
!
! Examples
!
! - [test 1](|classes|Legendre1D/examples/GetRecurrenceCoeff_test_1.F90)
!
! See also: [[Orthopol_GetRecurrenceCoeff2]], [[Orthopol_GetAlpha]],
! [[Orthopol_GetBeta]]

INTERFACE
  MODULE PURE FUNCTION Orthopol_GetRecurrenceCoeff(obj, n) RESULT(ans)
    CLASS(LegendreSpace1D_), INTENT(IN) :: obj
    !! Legendre space
    INTEGER(I4B), INTENT(IN) :: n
    !! number of coefficient pairs, use `n >= 1`
    REAL(DFP) :: ans(0:n - 1, 1:2)
    !! `ans(:, 1)` is $\alpha_j$ and `ans(:, 2)` is $\beta_j$
  END FUNCTION Orthopol_GetRecurrenceCoeff
END INTERFACE

!----------------------------------------------------------------------------
!                                                GetRecurrenceCoeff2@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-17
! summary: Returns the recurrence coefficients of Legendre polynomials
!
! Returns `n` triples of coefficients $A_j$, $B_j$ and $C_j$. They define
! the three term recurrence of the standard Legendre polynomials $P_j$.
!
! $$ P_{j+1} = (A_j x + B_j) P_j - C_j P_{j-1} $$
!
! The columns of `ans` hold $A_j$, $B_j$ and $C_j$. Rows start at
! index `0`. To use the recurrence, start from $P_0 = 1$ and $P_1 = x$.
!
! Formula:
!   $$ A_j = \frac{2j+1}{j+1}, \quad B_j = 0, \quad C_j = \frac{j}{j+1} $$
!
! Examples
!
! - [test 1](|classes|Legendre1D/examples/GetRecurrenceCoeff2_test_1.F90)
!
! See also: [[Orthopol_GetRecurrenceCoeff]]

INTERFACE
  MODULE PURE FUNCTION Orthopol_GetRecurrenceCoeff2(obj, n) RESULT(ans)
    CLASS(LegendreSpace1D_), INTENT(IN) :: obj
    !! Legendre space
    INTEGER(I4B), INTENT(IN) :: n
    !! number of coefficient triples, use `n >= 1`
    REAL(DFP) :: ans(0:n - 1, 1:3)
    !! `ans(:, 1)` is $A_j$, `ans(:, 2)` is $B_j$, `ans(:, 3)` is $C_j$
  END FUNCTION Orthopol_GetRecurrenceCoeff2
END INTERFACE

!----------------------------------------------------------------------------
!                                                           GetAlpha@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-17
! summary: Returns the coefficient alpha of the monic Legendre recurrence
!
! Returns $\alpha_n$ in the recurrence of the monic Legendre polynomials
! $\pi_j$. A monic polynomial has leading coefficient one.
!
! $$ \pi_{n+1} = (x - \alpha_n) \pi_n - \beta_n \pi_{n-1} $$
!
! The result is always zero, because the Legendre polynomials are
! symmetric about `x = 0`.
!
! Examples
!
! - [test 1](|classes|Legendre1D/examples/GetAlpha_test_1.F90)
!
! See also: [[Orthopol_GetBeta]], [[Orthopol_GetRecurrenceCoeff]]

INTERFACE
  MODULE PURE FUNCTION Orthopol_GetAlpha(obj, n) RESULT(ans)
    CLASS(LegendreSpace1D_), INTENT(IN) :: obj
    !! Legendre space
    INTEGER(I4B), INTENT(IN) :: n
    !! index of the coefficient, use `n >= 0`
    REAL(DFP) :: ans
    !! the coefficient $\alpha_n$, always zero
  END FUNCTION Orthopol_GetAlpha
END INTERFACE

!----------------------------------------------------------------------------
!                                                           GetBeta@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-17
! summary: Returns the coefficient beta of the monic Legendre recurrence
!
! Returns $\beta_n$ in the recurrence of the monic Legendre polynomials
! $\pi_j$. A monic polynomial has leading coefficient one.
!
! $$ \pi_{n+1} = (x - \alpha_n) \pi_n - \beta_n \pi_{n-1} $$
!
! For `n = 0`, the value is the integral of the weight over `[-1, 1]`,
! which is `2`.
!
! Formula:
!   $$ \beta_0 = 2, \quad \beta_n = \frac{n^2}{4n^2-1} \;\; (n \ge 1) $$
!
! Examples
!
! - [test 1](|classes|Legendre1D/examples/GetBeta_test_1.F90)
!
! See also: [[Orthopol_GetAlpha]], [[Orthopol_GetRecurrenceCoeff]]

INTERFACE
  MODULE PURE FUNCTION Orthopol_GetBeta(obj, n) RESULT(ans)
    CLASS(LegendreSpace1D_), INTENT(IN) :: obj
    !! Legendre space
    INTEGER(I4B), INTENT(IN) :: n
    !! index of the coefficient, use `n >= 0`
    REAL(DFP) :: ans
    !! the coefficient $\beta_n$
  END FUNCTION Orthopol_GetBeta
END INTERFACE

!----------------------------------------------------------------------------
!                                                   GetLeadingCoeff@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-17
! summary: Returns the leading coefficient of a Legendre polynomial
!
! Returns the coefficient of $x^n$ in the standard Legendre polynomial of
! degree `n`.
!
! Formula:
!   $$ k_n = \frac{(2n)!}{2^n (n!)^2} = \prod_{k=1}^{n}\frac{2k-1}{k} $$
!
! Examples
!
! - [test 1](|classes|Legendre1D/examples/GetLeadingCoeff_test_1.F90)
!
! See also: [[Orthopol_GetLeadingCoeffRatio]]

INTERFACE
  MODULE PURE FUNCTION Orthopol_GetLeadingCoeff(obj, n) RESULT(ans)
    CLASS(LegendreSpace1D_), INTENT(IN) :: obj
    !! Legendre space
    INTEGER(I4B), INTENT(IN) :: n
    !! polynomial degree, use `n >= 0`
    REAL(DFP) :: ans
    !! coefficient of $x^n$ in the degree `n` polynomial
  END FUNCTION Orthopol_GetLeadingCoeff
END INTERFACE

!----------------------------------------------------------------------------
!                                               GetLeadingCoeffRatio@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-17
! summary: Returns the ratio of two consecutive leading coefficients
!
! Returns the leading coefficient of the standard Legendre polynomial of
! degree `n+1`, divided by the one of degree `n`.
!
! Formula:
!   $$ \frac{k_{n+1}}{k_n} = \frac{2n+1}{n+1} $$
!
! Examples
!
! - [test 1](|classes|Legendre1D/examples/GetLeadingCoeffRatio_test_1.F90)
!
! See also: [[Orthopol_GetLeadingCoeff]]

INTERFACE
  MODULE PURE FUNCTION Orthopol_GetLeadingCoeffRatio(obj, n) RESULT(ans)
    CLASS(LegendreSpace1D_), INTENT(IN) :: obj
    !! Legendre space
    INTEGER(I4B), INTENT(IN) :: n
    !! polynomial degree, use `n >= 0`
    REAL(DFP) :: ans
    !! ratio of the leading coefficients of degree `n+1` and `n`
  END FUNCTION Orthopol_GetLeadingCoeffRatio
END INTERFACE

!----------------------------------------------------------------------------
!                                                        GetNormSqr@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-17
! summary: Returns the squared norm of a Legendre polynomial
!
! Returns the integral of the square of the standard Legendre polynomial
! of degree `n` over `[-1, 1]`. The weight is `1`.
!
! Formula:
!   $$ h_n = \int_{-1}^{1} P_n(x)^2 \, dx = \frac{2}{2n+1} $$
!
! Examples
!
! - [test 1](|classes|Legendre1D/examples/GetNormSqr_test_1.F90)
!
! See also: [[Orthopol_GetNormSqr2]], [[Orthopol_GetNormSqrRatio]]

INTERFACE
  MODULE PURE FUNCTION Orthopol_GetNormSqr(obj, n) RESULT(ans)
    CLASS(LegendreSpace1D_), INTENT(IN) :: obj
    !! Legendre space
    INTEGER(I4B), INTENT(IN) :: n
    !! polynomial degree, use `n >= 0`
    REAL(DFP) :: ans
    !! squared norm of the degree `n` polynomial
  END FUNCTION Orthopol_GetNormSqr
END INTERFACE

!----------------------------------------------------------------------------
!                                                        GetNormSqr2@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-17
! summary: Returns the squared norms of Legendre polynomials of degree 0 to n
!
! Returns the squared norm of every standard Legendre polynomial from
! degree `0` to degree `n`. The weight is `1` on `[-1, 1]`.
!
! Formula:
!   $$ h_j = \frac{2}{2j+1}, \quad 0 \le j \le n $$
!
! Examples
!
! - [test 1](|classes|Legendre1D/examples/GetNormSqr2_test_1.F90)
!
! See also: [[Orthopol_GetNormSqr]]

INTERFACE
  MODULE PURE FUNCTION Orthopol_GetNormSqr2(obj, n) RESULT(ans)
    CLASS(LegendreSpace1D_), INTENT(IN) :: obj
    !! Legendre space
    INTEGER(I4B), INTENT(IN) :: n
    !! highest polynomial degree, use `n >= 0`
    REAL(DFP) :: ans(0:n)
    !! squared norms, `ans(j)` is the value for degree `j`
  END FUNCTION Orthopol_GetNormSqr2
END INTERFACE

!----------------------------------------------------------------------------
!                                                   GetNormSqrRatio@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-17
! summary: Returns the ratio of two consecutive squared norms
!
! Returns the squared norm of the Legendre polynomial of degree `n+1`,
! divided by the one of degree `n`.
!
! Formula:
!   $$ \frac{h_{n+1}}{h_n} = \frac{2n+1}{2n+3} $$
!
! Examples
!
! - [test 1](|classes|Legendre1D/examples/GetNormSqrRatio_test_1.F90)
!
! See also: [[Orthopol_GetNormSqr]]

INTERFACE
  MODULE PURE FUNCTION Orthopol_GetNormSqrRatio(obj, n) RESULT(ans)
    CLASS(LegendreSpace1D_), INTENT(IN) :: obj
    !! Legendre space
    INTEGER(I4B), INTENT(IN) :: n
    !! polynomial degree, use `n >= 0`
    REAL(DFP) :: ans
    !! ratio of the squared norms of degree `n+1` and `n`
  END FUNCTION Orthopol_GetNormSqrRatio
END INTERFACE

!----------------------------------------------------------------------------
!                                                          GetZeros@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-17
! summary: Returns the zeros of a Legendre polynomial
!
! Returns the `n` zeros of the Legendre polynomial of degree `n`.
! All zeros lie inside `(-1, 1)`. Do not rely on their order.
!
! Examples
!
! - [test 1](|classes|Legendre1D/examples/GetZeros_test_1.F90)
!
! See also: [[Orthopol_GetQuadrature]]

INTERFACE
  MODULE FUNCTION Orthopol_GetZeros(obj, n) RESULT(ans)
    CLASS(LegendreSpace1D_), INTENT(IN) :: obj
    !! Legendre space
    INTEGER(I4B), INTENT(IN) :: n
    !! polynomial degree, use `n >= 1`
    REAL(DFP) :: ans(n)
    !! the `n` zeros
  END FUNCTION Orthopol_GetZeros
END INTERFACE

!----------------------------------------------------------------------------
!                                                     GetQuadrature@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-17
! summary: Returns the points and weights of a Legendre quadrature rule
!
! Returns `n` quadrature points and the matching weights on `[-1, 1]`.
! The argument `quadType` selects the rule.
!
! - `Gauss`: the Gauss-Legendre rule.
! - `GaussRadauLeft`: the Gauss-Radau rule that includes the point -1.
! - `GaussRadauRight`: the Gauss-Radau rule that includes the point +1.
! - `GaussLobatto`: the Gauss-Lobatto rule. It includes both end points.
!
! The constants are components of `TypeQuadratureOpt` in `BaseType`.
!
! Formula:
!   $$ \int_{-1}^{1} f(x)\,dx \simeq \sum_{i=1}^{n} w_i f(x_i) $$
!
! Examples
!
! - [test 1](|classes|Legendre1D/examples/GetQuadrature_test_1.F90)
!
! See also: [[Orthopol_GetZeros]]

INTERFACE
  MODULE FUNCTION Orthopol_GetQuadrature(obj, n, quadType) RESULT(ans)
    CLASS(LegendreSpace1D_), INTENT(IN) :: obj
    !! Legendre space
    INTEGER(I4B), INTENT(IN) :: n
    !! number of points, use `n >= 1`
    INTEGER(I4B), INTENT(IN) :: quadType
    !! rule to use: `Gauss`, `GaussRadauLeft`, `GaussRadauRight` or
    !! `GaussLobatto`
    REAL(DFP) :: ans(n, 2)
    !! `ans(:, 1)` holds the points and `ans(:, 2)` holds the weights
  END FUNCTION Orthopol_GetQuadrature
END INTERFACE

!----------------------------------------------------------------------------
!                                                          EvalAll@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-17
! summary: Evaluates the Legendre polynomials of degree 0 to n at a point
!
! Returns the values of $P_0, P_1, \ldots, P_n$ at the point `x`.
!
! Examples
!
! - [test 1](|classes|Legendre1D/examples/EvalAll_test_1.F90)
!
! See also: [[Orthopol_EvalAll2]], [[Orthopol_Eval1]]

INTERFACE
  MODULE PURE FUNCTION Orthopol_EvalAll1(obj, n, x) RESULT(ans)
    CLASS(LegendreSpace1D_), INTENT(IN) :: obj
    !! Legendre space
    INTEGER(I4B), INTENT(IN) :: n
    !! highest polynomial degree, use `n >= 0`
    REAL(DFP), INTENT(IN) :: x
    !! point of evaluation, meant for `[-1, 1]`
    REAL(DFP) :: ans(n + 1)
    !! `ans(j+1)` is the value of the degree `j` polynomial at `x`
  END FUNCTION Orthopol_EvalAll1
END INTERFACE

!----------------------------------------------------------------------------
!                                                          EvalAll@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-17
! summary: Evaluates the Legendre polynomials of degree 0 to n at points
!
! Returns the values of $P_0, P_1, \ldots, P_n$ at every point of `x`.
! Each row of `ans` belongs to one point. Each column belongs to one
! degree.
!
! Examples
!
! - [test 1](|classes|Legendre1D/examples/EvalAll_test_1.F90)
!
! See also: [[Orthopol_EvalAll1]], [[Orthopol_Eval2]]

INTERFACE
  MODULE PURE FUNCTION Orthopol_EvalAll2(obj, n, x) RESULT(ans)
    CLASS(LegendreSpace1D_), INTENT(IN) :: obj
    !! Legendre space
    INTEGER(I4B), INTENT(IN) :: n
    !! highest polynomial degree, use `n >= 0`
    REAL(DFP), INTENT(IN) :: x(:)
    !! points of evaluation, meant for `[-1, 1]`
    REAL(DFP) :: ans(SIZE(x), n + 1)
    !! `ans(i, j+1)` is the value of the degree `j` polynomial at `x(i)`
  END FUNCTION Orthopol_EvalAll2
END INTERFACE

!----------------------------------------------------------------------------
!                                                          Eval@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-17
! summary: Evaluates the Legendre polynomial of degree n at a point
!
! Returns the value of $P_n$ at the point `x`.
! The routine does not check that `x` lies in `[-1, 1]`.
!
! Examples
!
! - [test 1](|classes|Legendre1D/examples/Eval_test_1.F90)
!
! See also: [[Orthopol_Eval2]], [[Orthopol_EvalAll1]]

INTERFACE
  MODULE PURE FUNCTION Orthopol_Eval1(obj, n, x) RESULT(ans)
    CLASS(LegendreSpace1D_), INTENT(IN) :: obj
    !! Legendre space
    INTEGER(I4B), INTENT(IN) :: n
    !! polynomial degree, use `n >= 0`
    REAL(DFP), INTENT(IN) :: x
    !! point of evaluation, meant for `[-1, 1]`
    REAL(DFP) :: ans
    !! value of the degree `n` polynomial at `x`
  END FUNCTION Orthopol_Eval1
END INTERFACE

!----------------------------------------------------------------------------
!                                                          Eval@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-17
! summary: Evaluates the Legendre polynomial of degree n at several points
!
! Returns the value of $P_n$ at every point of `x`.
! The routine does not check that the points lie in `[-1, 1]`.
!
! Examples
!
! - [test 1](|classes|Legendre1D/examples/Eval_test_1.F90)
!
! See also: [[Orthopol_Eval1]], [[Orthopol_EvalAll2]]

INTERFACE
  MODULE PURE FUNCTION Orthopol_Eval2(obj, n, x) RESULT(ans)
    CLASS(LegendreSpace1D_), INTENT(IN) :: obj
    !! Legendre space
    INTEGER(I4B), INTENT(IN) :: n
    !! polynomial degree, use `n >= 0`
    REAL(DFP), INTENT(IN) :: x(:)
    !! points of evaluation, meant for `[-1, 1]`
    REAL(DFP) :: ans(SIZE(x))
    !! `ans(i)` is the value of the degree `n` polynomial at `x(i)`
  END FUNCTION Orthopol_Eval2
END INTERFACE

!----------------------------------------------------------------------------
!                                                          EvalSum@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-17
! summary: Evaluates a finite Legendre series at a point
!
! Returns the value of the series at the point `x`.
!
! Formula:
!   $$ ans = \sum_{j=0}^{n} c_j P_j(x) $$
!
! where $c_j$ is `coeff(j)`.
!
! Examples
!
! - [test 1](|classes|Legendre1D/examples/EvalSum_test_1.F90)
!
! See also: [[Orthopol_EvalSum2]]

INTERFACE
  MODULE PURE FUNCTION Orthopol_EvalSum1(obj, n, x, coeff) RESULT(ans)
    CLASS(LegendreSpace1D_), INTENT(IN) :: obj
    !! Legendre space
    INTEGER(I4B), INTENT(IN) :: n
    !! highest polynomial degree, use `n >= 0`
    REAL(DFP), INTENT(IN) :: x
    !! point of evaluation
    REAL(DFP), INTENT(IN) :: coeff(0:n)
    !! series coefficients, `coeff(j)` multiplies the degree `j` polynomial
    REAL(DFP) :: ans
    !! value of the series at `x`
  END FUNCTION Orthopol_EvalSum1
END INTERFACE

!----------------------------------------------------------------------------
!                                                          EvalSum@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-17
! summary: Evaluates a finite Legendre series at several points
!
! Returns the value of the series at each point of `x`.
!
! Formula:
!   $$ ans_i = \sum_{j=0}^{n} c_j P_j(x_i) $$
!
! where $c_j$ is `coeff(j)`.
!
! Examples
!
! - [test 1](|classes|Legendre1D/examples/EvalSum_test_1.F90)
!
! See also: [[Orthopol_EvalSum1]]

INTERFACE
  MODULE PURE FUNCTION Orthopol_EvalSum2(obj, n, x, coeff) RESULT(ans)
    CLASS(LegendreSpace1D_), INTENT(IN) :: obj
    !! Legendre space
    INTEGER(I4B), INTENT(IN) :: n
    !! highest polynomial degree, use `n >= 0`
    REAL(DFP), INTENT(IN) :: x(:)
    !! points of evaluation
    REAL(DFP), INTENT(IN) :: coeff(0:n)
    !! series coefficients, `coeff(j)` multiplies the degree `j` polynomial
    REAL(DFP) :: ans(SIZE(x))
    !! value of the series at each point of `x`
  END FUNCTION Orthopol_EvalSum2
END INTERFACE

!----------------------------------------------------------------------------
!                                                   GradientEvalAll@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-17
! summary: Evaluates the derivatives of the Legendre polynomials of degree
!   0 to n at a point
!
! Returns the first derivative of each polynomial `P_0` to `P_n` at the
! point `x`.
!
! Examples
!
! - [test 1](|classes|Legendre1D/examples/GradientEvalAll_test_1.F90)
!
! See also: [[Orthopol_GradientEvalAll2]]

INTERFACE
  MODULE PURE FUNCTION Orthopol_GradientEvalAll1(obj, n, x) RESULT(ans)
    CLASS(LegendreSpace1D_), INTENT(IN) :: obj
    !! Legendre space
    INTEGER(I4B), INTENT(IN) :: n
    !! highest polynomial degree, use `n >= 0`
    REAL(DFP), INTENT(IN) :: x
    !! point of evaluation
    REAL(DFP) :: ans(n + 1)
    !! `ans(j + 1)` is the derivative of the degree `j` polynomial at `x`
  END FUNCTION Orthopol_GradientEvalAll1
END INTERFACE

!----------------------------------------------------------------------------
!                                                    GradientEvalAll@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-17
! summary: Evaluates the derivatives of the Legendre polynomials of degree
!   0 to n at several points
!
! Returns the first derivative of each polynomial `P_0` to `P_n` at
! each point of `x`.
!
! Examples
!
! - [test 1](|classes|Legendre1D/examples/GradientEvalAll_test_1.F90)
!
! See also: [[Orthopol_GradientEvalAll1]]

INTERFACE
  MODULE PURE FUNCTION Orthopol_GradientEvalAll2(obj, n, x) RESULT(ans)
    CLASS(LegendreSpace1D_), INTENT(IN) :: obj
    !! Legendre space
    INTEGER(I4B), INTENT(IN) :: n
    !! highest polynomial degree, use `n >= 0`
    REAL(DFP), INTENT(IN) :: x(:)
    !! points of evaluation
    REAL(DFP) :: ans(SIZE(x), n + 1)
    !! `ans(i, j + 1)` is the derivative of the degree `j` polynomial
    !! at `x(i)`
  END FUNCTION Orthopol_GradientEvalAll2
END INTERFACE

!----------------------------------------------------------------------------
!                                                      GradientEval@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-17
! summary: Evaluates the derivative of the Legendre polynomial of degree n
!   at a point
!
! Returns the first derivative of `P_n` at the point `x`.
!
! Examples
!
! - [test 1](|classes|Legendre1D/examples/GradientEval_test_1.F90)
!
! See also: [[Orthopol_GradientEval2]]

INTERFACE
  MODULE PURE FUNCTION Orthopol_GradientEval1(obj, n, x) RESULT(ans)
    CLASS(LegendreSpace1D_), INTENT(IN) :: obj
    !! Legendre space
    INTEGER(I4B), INTENT(IN) :: n
    !! polynomial degree, use `n >= 0`
    REAL(DFP), INTENT(IN) :: x
    !! point of evaluation
    REAL(DFP) :: ans
    !! derivative of the degree `n` polynomial at `x`
  END FUNCTION Orthopol_GradientEval1
END INTERFACE

!----------------------------------------------------------------------------
!                                                       GradientEval@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-17
! summary: Evaluates the derivative of the Legendre polynomial of degree n
!   at several points
!
! Returns the first derivative of `P_n` at each point of `x`.
!
! Examples
!
! - [test 1](|classes|Legendre1D/examples/GradientEval_test_1.F90)
!
! See also: [[Orthopol_GradientEval1]]

INTERFACE
  MODULE PURE FUNCTION Orthopol_GradientEval2(obj, n, x) RESULT(ans)
    CLASS(LegendreSpace1D_), INTENT(IN) :: obj
    !! Legendre space
    INTEGER(I4B), INTENT(IN) :: n
    !! polynomial degree, use `n >= 0`
    REAL(DFP), INTENT(IN) :: x(:)
    !! points of evaluation
    REAL(DFP) :: ans(SIZE(x))
    !! derivative of the degree `n` polynomial at each point of `x`
  END FUNCTION Orthopol_GradientEval2
END INTERFACE

!----------------------------------------------------------------------------
!                                                    GradientEvalSum@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-17
! summary: Evaluates the first derivative of a finite Legendre series at
!   a point
!
! Returns the first derivative of the series at the point `x`.
!
! Formula:
!   $$ ans = \sum_{j=0}^{n} c_j P_j'(x) $$
!
! where $c_j$ is `coeff(j)`.
!
! Examples
!
! - [test 1](|classes|Legendre1D/examples/GradientEvalSum_test_1.F90)
!
! See also: [[Orthopol_GradientEvalSum2]], [[Orthopol_GradientEvalSum3]]

INTERFACE
  MODULE PURE FUNCTION Orthopol_GradientEvalSum1(obj, n, x, coeff) RESULT(ans)
    CLASS(LegendreSpace1D_), INTENT(IN) :: obj
    !! Legendre space
    INTEGER(I4B), INTENT(IN) :: n
    !! highest polynomial degree, use `n >= 0`
    REAL(DFP), INTENT(IN) :: x
    !! point of evaluation
    REAL(DFP), INTENT(IN) :: coeff(0:n)
    !! series coefficients, `coeff(j)` multiplies the degree `j` polynomial
    REAL(DFP) :: ans
    !! first derivative of the series at `x`
  END FUNCTION Orthopol_GradientEvalSum1
END INTERFACE

!----------------------------------------------------------------------------
!                                                    GradientEvalSum@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-17
! summary: Evaluates the first derivative of a finite Legendre series at
!   several points
!
! Returns the first derivative of the series at each point of `x`.
!
! Formula:
!   $$ ans_i = \sum_{j=0}^{n} c_j P_j'(x_i) $$
!
! where $c_j$ is `coeff(j)`.
!
! Examples
!
! - [test 1](|classes|Legendre1D/examples/GradientEvalSum_test_1.F90)
!
! See also: [[Orthopol_GradientEvalSum1]], [[Orthopol_GradientEvalSum4]]

INTERFACE
  MODULE PURE FUNCTION Orthopol_GradientEvalSum2(obj, n, x, coeff) RESULT(ans)
    CLASS(LegendreSpace1D_), INTENT(IN) :: obj
    !! Legendre space
    INTEGER(I4B), INTENT(IN) :: n
    !! highest polynomial degree, use `n >= 0`
    REAL(DFP), INTENT(IN) :: x(:)
    !! points of evaluation
    REAL(DFP), INTENT(IN) :: coeff(0:n)
    !! series coefficients, `coeff(j)` multiplies the degree `j` polynomial
    REAL(DFP) :: ans(SIZE(x))
    !! first derivative of the series at each point of `x`
  END FUNCTION Orthopol_GradientEvalSum2
END INTERFACE

!----------------------------------------------------------------------------
!                                                    GradientEvalSum@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-17
! summary: Evaluates the k-th derivative of a finite Legendre series at
!   a point
!
! Returns the derivative of order `k` of the series at the point `x`.
!
! Examples
!
! - [test 1](|classes|Legendre1D/examples/GradientEvalSum_test_1.F90)
!
! See also: [[Orthopol_GradientEvalSum1]], [[Orthopol_GradientEvalSum4]]

INTERFACE
  MODULE PURE FUNCTION Orthopol_GradientEvalSum3(obj, n, x, coeff, k) &
    & RESULT(ans)
    CLASS(LegendreSpace1D_), INTENT(IN) :: obj
    !! Legendre space
    INTEGER(I4B), INTENT(IN) :: n
    !! highest polynomial degree, use `n >= 0`
    REAL(DFP), INTENT(IN) :: x
    !! point of evaluation
    REAL(DFP), INTENT(IN) :: coeff(0:n)
    !! series coefficients, `coeff(j)` multiplies the degree `j` polynomial
    INTEGER(I4B), INTENT(IN) :: k
    !! order of the derivative
    REAL(DFP) :: ans
    !! derivative of order `k` of the series at `x`
  END FUNCTION Orthopol_GradientEvalSum3
END INTERFACE

!----------------------------------------------------------------------------
!                                                    GradientEvalSum@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-17
! summary: Evaluates the k-th derivative of a finite Legendre series at
!   several points
!
! Returns the derivative of order `k` of the series at each point of `x`.
!
! Examples
!
! - [test 1](|classes|Legendre1D/examples/GradientEvalSum_test_1.F90)
!
! See also: [[Orthopol_GradientEvalSum2]], [[Orthopol_GradientEvalSum3]]

INTERFACE
  MODULE PURE FUNCTION Orthopol_GradientEvalSum4(obj, n, x, coeff, k) &
    & RESULT(ans)
    CLASS(LegendreSpace1D_), INTENT(IN) :: obj
    !! Legendre space
    INTEGER(I4B), INTENT(IN) :: n
    !! highest polynomial degree, use `n >= 0`
    REAL(DFP), INTENT(IN) :: x(:)
    !! points of evaluation
    REAL(DFP), INTENT(IN) :: coeff(0:n)
    !! series coefficients, `coeff(j)` multiplies the degree `j` polynomial
    INTEGER(I4B), INTENT(IN) :: k
    !! order of the derivative
    REAL(DFP) :: ans(SIZE(x))
    !! derivative of order `k` of the series at each point of `x`
  END FUNCTION Orthopol_GradientEvalSum4
END INTERFACE

!----------------------------------------------------------------------------
!                                                          Transform@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-13
! summary: Computes the discrete Legendre transform of nodal values
!
! Converts the values of a function at quadrature points into the
! coefficients of its Legendre series of degree 0 to `n`.
!
! Each coefficient is a weighted sum over the quadrature points. The
! sum uses the values `coeff`, the weights `w` and the polynomial
! values at `x`.
!
! @note
! The arrays `coeff`, `x` and `w` hold one entry per quadrature point.
! The interface declares them with `n + 1` entries.
! @endnote
!
! Examples
!
! - [test 1](|classes|Legendre1D/examples/Transform_test_1.F90)
!
! See also: [[Orthopol_Transform2]], [[Orthopol_InvTransform1]]

INTERFACE
  MODULE PURE FUNCTION Orthopol_Transform1(obj, n, coeff, x, w, quadType) &
    & RESULT(ans)
    CLASS(LegendreSpace1D_), INTENT(IN) :: obj
    !! Legendre space
    INTEGER(I4B), INTENT(IN) :: n
    !! highest polynomial degree, use `n >= 0`
    REAL(DFP), INTENT(IN) :: coeff(0:n)
    !! function values at the quadrature points `x`
    REAL(DFP), INTENT(IN) :: x(0:n)
    !! quadrature points
    REAL(DFP), INTENT(IN) :: w(0:n)
    !! quadrature weights, one for each point of `x`
    INTEGER(I4B), INTENT(IN) :: quadType
    !! quadrature type: Gauss, GaussLobatto, GaussRadauLeft or
    !! GaussRadauRight
    REAL(DFP) :: ans(0:n)
    !! Legendre series coefficients, `ans(j)` for the degree `j`
  END FUNCTION Orthopol_Transform1
END INTERFACE

!----------------------------------------------------------------------------
!                                                         Transform@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-13
! summary: Computes the discrete Legendre transform of a function
!
! Returns the coefficients of the Legendre series of `f` on the
! interval from `x1` to `x2`. The series has degree 0 to `n`.
!
! The routine maps the quadrature points of `[-1, 1]` to the interval.
! It then evaluates `f` at the mapped points. It uses the values to
! compute the coefficients.
!
! Examples
!
! - [test 1](|classes|Legendre1D/examples/Transform_test_1.F90)
!   second case, `f(x) = x*x` on `[0, 2]`
!
! See also: [[Orthopol_Transform1]], [[Orthopol_InvTransform1]]

INTERFACE
  MODULE FUNCTION Orthopol_Transform2(obj, n, f, quadType, x1, x2) &
    RESULT(ans)
    CLASS(LegendreSpace1D_), INTENT(IN) :: obj
    !! Legendre space
    INTEGER(I4B), INTENT(IN) :: n
    !! highest polynomial degree, use `n >= 0`
    PROCEDURE(iface_1DFunction), POINTER, INTENT(IN) :: f
    !! function of one real variable, it must point to a function
    INTEGER(I4B), INTENT(IN) :: quadType
    !! quadrature type: Gauss, GaussLobatto, GaussRadauLeft or
    !! GaussRadauRight
    REAL(DFP), INTENT(IN) :: x1, x2
    !! left and right end of the interval of `f`
    REAL(DFP) :: ans(0:n)
    !! Legendre series coefficients, `ans(j)` for the degree `j`
  END FUNCTION Orthopol_Transform2
END INTERFACE

!----------------------------------------------------------------------------
!                                                      InvTransform@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-13
! summary: Evaluates a Legendre series at one point
!
! Converts Legendre coefficients back to a function value.
! It sums the polynomials of degree 0 to `n`, each times its
! coefficient, at the point `x`.
!
! Examples
!
! - [test 1](|classes|Legendre1D/examples/InvTransform_test_1.F90)
!
! See also: [[Orthopol_InvTransform2]], [[Orthopol_Transform1]]

INTERFACE
  MODULE PURE FUNCTION Orthopol_InvTransform1(obj, n, coeff, x) &
    RESULT(ans)
    CLASS(LegendreSpace1D_), INTENT(IN) :: obj
    !! Legendre space
    INTEGER(I4B), INTENT(IN) :: n
    !! highest polynomial degree, use `n >= 0`
    REAL(DFP), INTENT(IN) :: coeff(0:n)
    !! series coefficients, `coeff(j)` multiplies the degree `j` polynomial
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
! summary: Evaluates a Legendre series at several points
!
! Converts Legendre coefficients back to function values.
! It sums the polynomials of degree 0 to `n`, each times its
! coefficient, at every point of `x`.
!
! Examples
!
! - [test 1](|classes|Legendre1D/examples/InvTransform_test_1.F90)
!   second case, several points
!
! See also: [[Orthopol_InvTransform1]], [[Orthopol_Transform1]]

INTERFACE
  MODULE PURE FUNCTION Orthopol_InvTransform2(obj, n, coeff, x) &
    RESULT(ans)
    CLASS(LegendreSpace1D_), INTENT(IN) :: obj
    !! Legendre space
    INTEGER(I4B), INTENT(IN) :: n
    !! highest polynomial degree, use `n >= 0`
    REAL(DFP), INTENT(IN) :: coeff(0:n)
    !! series coefficients, `coeff(j)` multiplies the degree `j` polynomial
    REAL(DFP), INTENT(IN) :: x(:)
    !! points of evaluation
    REAL(DFP) :: ans(SIZE(x))
    !! value of the series at each point of `x`
  END FUNCTION Orthopol_InvTransform2
END INTERFACE

!----------------------------------------------------------------------------
!                                                      GradientCoeff@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-13
! summary: Returns the Legendre coefficients of the derivative
!
! Takes the Legendre coefficients of a function. Returns the
! coefficients of its first derivative in the same basis.
!
! The result has `n + 1` entries. The last entry, `ans(n)`, is zero,
! because the derivative has degree `n - 1`.
!
! See also: [[Orthopol_Transform1]], [[Orthopol_DMatrix]]

INTERFACE
  MODULE PURE FUNCTION Orthopol_GradientCoeff(obj, n, coeff) RESULT(ans)
    CLASS(LegendreSpace1D_), INTENT(IN) :: obj
    !! Legendre space
    INTEGER(I4B), INTENT(IN) :: n
    !! highest polynomial degree, use `n >= 0`
    REAL(DFP), INTENT(IN) :: coeff(0:n)
    !! series coefficients of the function, for example from `Transform`
    REAL(DFP) :: ans(0:n)
    !! series coefficients of the derivative, `ans(j)` for the degree `j`
  END FUNCTION Orthopol_GradientCoeff
END INTERFACE

!----------------------------------------------------------------------------
!                                                            DMatrix@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-13
! summary: Returns the nodal first derivative matrix
!
! Returns the matrix `D` that differentiates a function known at the
! quadrature points `x`. Multiplying `D` by the nodal values gives the
! derivative at the same points.
!
! If `quadType` is not `Gauss` or `GaussLobatto`, the result is a zero
! matrix. The routine prints no error.
!
! Formula:
!   $$f'(x_i)=\sum_{j=0}^{n}D_{ij} f(x_j)$$
!
! See also: [[Orthopol_GradientCoeff]]

INTERFACE
  MODULE PURE FUNCTION Orthopol_DMatrix(obj, n, x, quadType) RESULT(ans)
    CLASS(LegendreSpace1D_), INTENT(IN) :: obj
    !! Legendre space
    INTEGER(I4B), INTENT(IN) :: n
      !! interpolation degree, `x` holds `n + 1` points
    REAL(DFP), INTENT(IN) :: x(0:n)
      !! quadrature points
    INTEGER(I4B), INTENT(IN) :: quadType
      !! quadrature type: Gauss or GaussLobatto
    REAL(DFP) :: ans(0:n, 0:n)
      !! derivative matrix
  END FUNCTION Orthopol_DMatrix
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE LegendreSpace1D_Class
