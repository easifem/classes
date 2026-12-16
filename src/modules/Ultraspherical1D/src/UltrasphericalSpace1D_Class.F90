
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
! summary: Space of Ultraspherical polynomial is defined

MODULE UltrasphericalSpace1D_Class
USE AbstractOrthopolSpace1D_Class, ONLY: AbstractOrthopolSpace1D_
USE BaseType, ONLY: iface_1DFunction
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
IMPLICIT NONE
PRIVATE

!----------------------------------------------------------------------------
!                                                     UltrasphericalSpace1D_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-03
! summary: Space of ultraspherical (Gegenbauer) orthogonal polynomials
!
! This type holds the ultraspherical polynomials of parameter `lambda`.
! They are orthogonal on the interval `[-1, 1]`.
! The weight function is $(1-x^2)^{\lambda-1/2}$.
!
! The type extends [[AbstractOrthopolSpace1D_]]. It adds the parameter
! `lambda` and implements the polynomial methods for it.
!
! Use the function [[UltrasphericalSpace1D]] to create an object.
! It sets the domain to `[-1, 1]`.
!
! Examples
!
! - [test 1](|classes|Ultraspherical1D/examples/UltrasphericalSpace1D_test_1.F90)
!
! See also: [[UltrasphericalSpace1D]]
!
!{!pages/UltrasphericalSpace1D_.md!}

TYPE, EXTENDS(AbstractOrthopolSpace1D_) :: UltrasphericalSpace1D_
  PRIVATE
  REAL(DFP) :: lambda = 0.5_DFP
  !! parameter of the polynomials, must be greater than -0.5
CONTAINS
  PRIVATE
  PROCEDURE, PUBLIC, PASS(obj) :: DEALLOCATE => Orthopol_Deallocate
    !! Deallocate
  PROCEDURE, PUBLIC, PASS(obj) :: GetParam => Orthopol_GetParam
    !! Returns alpha and beta
  PROCEDURE, PUBLIC, PASS(obj) :: Display => Orthopol_Display
    !! Display the content of Ultraspherical polynomial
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
  !! Ratio of l!!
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
  !! Zeros of Ultraspherical orthogonal polynomials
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
  PROCEDURE, PUBLIC, PASS(obj) :: GradientCoeff => Orthopol_GradientCoeff
  !! Coefficient of Gradient
  PROCEDURE, PUBLIC, PASS(obj) :: DMatrix => Orthopol_DMatrix
  !! Differentiation matrix
END TYPE UltrasphericalSpace1D_

PUBLIC :: UltrasphericalSpace1D_

!----------------------------------------------------------------------------
!                                              UltrasphericalSpace1DPointer_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Holder of a pointer to [[UltrasphericalSpace1D_]]
!
! Use this type to build arrays of pointers to ultraspherical spaces.
! Fortran does not allow an array of pointers directly.
!
! Examples
!
! - [test 1](|classes|Ultraspherical1D/examples/UltrasphericalSpace1D_Pointer_test_1.F90)
!
! See also: [[UltrasphericalSpace1D_Pointer]]

TYPE :: UltrasphericalSpace1DPointer_
  CLASS(UltrasphericalSpace1D_), POINTER :: ptr => NULL()
  !! pointer to the space, null by default
END TYPE UltrasphericalSpace1DPointer_

PUBLIC :: UltrasphericalSpace1DPointer_

!----------------------------------------------------------------------------
!                                              UltrasphericalSpace1D@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-04
! summary: Creates a space of ultraspherical polynomials
!
! This function returns an [[UltrasphericalSpace1D_]] object for the given
! parameter `lambda`. The domain of the space is `[-1, 1]`.
!
! @note
! `lambda` must be greater than -0.5. A debug build raises an error for
! other values. It raises a warning for `lambda = 0`, because several
! methods do not support this value.
! @endnote
!
! Changes:
!   - 2026-12-16: A debug build checks `lambda`
!
! Examples
!
! - [test 1](|classes|Ultraspherical1D/examples/UltrasphericalSpace1D_test_1.F90)
! - [test 2](|classes|Ultraspherical1D/examples/UltrasphericalSpace1D_test_2.F90)
!   with invalid values of `lambda`
!
! See also: [[UltrasphericalSpace1D_Pointer1]]

INTERFACE
  MODULE FUNCTION UltrasphericalSpace1D1(lambda) &
    & RESULT(ans)
    REAL(DFP), INTENT(IN) :: lambda
    !! parameter of the polynomials, must be greater than -0.5
    TYPE(UltrasphericalSpace1D_) :: ans
    !! space of ultraspherical polynomials
  END FUNCTION UltrasphericalSpace1D1
END INTERFACE

INTERFACE UltrasphericalSpace1D
  MODULE PROCEDURE UltrasphericalSpace1D1
END INTERFACE UltrasphericalSpace1D

PUBLIC :: UltrasphericalSpace1D

!----------------------------------------------------------------------------
!                                      UltrasphericalSpace1D_Pointer@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-04
! summary: Creates a pointer to a space of ultraspherical polynomials
!
! This function allocates an [[UltrasphericalSpace1D_]] object for the
! given parameter `lambda` and returns a pointer to it. The domain of the
! space is `[-1, 1]`.
!
! @note
! The caller owns the allocated object.
! @endnote
!
! @note
! `lambda` must be greater than -0.5. A debug build raises an error for
! other values. It raises a warning for `lambda = 0`, because several
! methods do not support this value.
! @endnote
!
! Changes:
!   - 2026-12-16: A debug build checks `lambda`
!
! Examples
!
! - [test 1](|classes|Ultraspherical1D/examples/UltrasphericalSpace1D_Pointer_test_1.F90)
! - [test 2](|classes|Ultraspherical1D/examples/UltrasphericalSpace1D_Pointer_test_2.F90)
!   with invalid values of `lambda`
!
! See also: [[UltrasphericalSpace1D1]]

INTERFACE
  MODULE FUNCTION UltrasphericalSpace1D_Pointer1(lambda) RESULT(ans)
    REAL(DFP), INTENT(IN) :: lambda
    !! parameter of the polynomials, must be greater than -0.5
    CLASS(UltrasphericalSpace1D_), POINTER :: ans
    !! pointer to the new space
  END FUNCTION UltrasphericalSpace1D_Pointer1
END INTERFACE

INTERFACE UltrasphericalSpace1D_Pointer
  MODULE PROCEDURE UltrasphericalSpace1D_Pointer1
END INTERFACE UltrasphericalSpace1D_Pointer

PUBLIC :: UltrasphericalSpace1D_Pointer

!----------------------------------------------------------------------------
!                                                         Deallocate@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-04
! summary: Resets the space to its default state
!
! This subroutine releases the data held by the parent space.
! It then resets `lambda` to its default value `0.5`.
!
! Examples
!
! - [test 1](|classes|Ultraspherical1D/examples/Deallocate_test_1.F90)

INTERFACE
  MODULE SUBROUTINE Orthopol_Deallocate(obj)
    CLASS(UltrasphericalSpace1D_), INTENT(INOUT) :: obj
    !! the space to reset
  END SUBROUTINE Orthopol_Deallocate
END INTERFACE

!----------------------------------------------------------------------------
!                                                              Final@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-04
! summary: Finalizer of the ultraspherical space
!
! The compiler calls this subroutine when it destroys an object.
! It does the same as `Deallocate`.
!
! See also: [[Orthopol_Deallocate]]

INTERFACE
  MODULE SUBROUTINE Orthopol_Final(obj)
    TYPE(UltrasphericalSpace1D_), INTENT(INOUT) :: obj
    !! the space to finalize
  END SUBROUTINE Orthopol_Final
END INTERFACE

!----------------------------------------------------------------------------
!                                                           GetParam@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-17
! summary: Returns the parameter `lambda` of the space
!
! Examples
!
! - [test 1](|classes|Ultraspherical1D/examples/GetParam_test_1.F90)

INTERFACE
  MODULE PURE FUNCTION Orthopol_GetParam(obj) RESULT(ans)
    CLASS(UltrasphericalSpace1D_), INTENT(IN) :: obj
    !! the space
    REAL(DFP) :: ans
    !! the parameter `lambda`
  END FUNCTION Orthopol_GetParam
END INTERFACE

!----------------------------------------------------------------------------
!                                                            Display@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-17
! summary: Displays the content of the space
!
! This subroutine prints the message `msg`, the data of the parent space
! and the value of `lambda`.
!
! Changes:
!   - 2026-12-15: `obj` has `INTENT(IN)`
!
! Examples
!
! - [test 1](|classes|Ultraspherical1D/examples/Display_test_1.F90)

INTERFACE
  MODULE SUBROUTINE Orthopol_Display(obj, msg, unitno)
    CLASS(UltrasphericalSpace1D_), INTENT(IN) :: obj
    !! the space to display
    CHARACTER(LEN=*), INTENT(IN) :: msg
    !! message printed before the content
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitno
    !! unit number of the output
  END SUBROUTINE Orthopol_Display
END INTERFACE

!----------------------------------------------------------------------------
!                                                 GetRecurrenceCoeff@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-17
! summary: Returns the recurrence coefficients of monic polynomials
!
! This function returns `alpha` and `beta` for the orders 0 to `n - 1`.
! They define the three-term recurrence of the monic polynomials.
!
! Formula:
!   $$ \pi_{k+1} = (x - \alpha_k) \pi_k - \beta_k \pi_{k-1} $$
!
! Examples
!
! - [test 1](|classes|Ultraspherical1D/examples/GetRecurrenceCoeff_test_1.F90)
!
! See also: [[Orthopol_GetRecurrenceCoeff2]]

INTERFACE
  MODULE PURE FUNCTION Orthopol_GetRecurrenceCoeff(obj, n) RESULT(ans)
    CLASS(UltrasphericalSpace1D_), INTENT(IN) :: obj
    !! the space
    INTEGER(I4B), INTENT(IN) :: n
    !! number of coefficients
    REAL(DFP) :: ans(0:n - 1, 1:2)
    !! `ans(:,1)` holds `alpha` and `ans(:,2)` holds `beta`
  END FUNCTION Orthopol_GetRecurrenceCoeff
END INTERFACE

!----------------------------------------------------------------------------
!                                                GetRecurrenceCoeff2@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-17
! summary: Returns the recurrence coefficients of the polynomials
!
! This function returns `a`, `b` and `c` for the orders 0 to `n - 1`.
! They define the three-term recurrence of the polynomials themselves.
! These polynomials are not monic.
!
! Formula:
!   $$ P_{k+1} = (a_k x + b_k) P_k - c_k P_{k-1} $$
!
! Examples
!
! - [test 1](|classes|Ultraspherical1D/examples/GetRecurrenceCoeff2_test_1.F90)
!
! See also: [[Orthopol_GetRecurrenceCoeff]]

INTERFACE
  MODULE PURE FUNCTION Orthopol_GetRecurrenceCoeff2(obj, n) RESULT(ans)
    CLASS(UltrasphericalSpace1D_), INTENT(IN) :: obj
    !! the space
    INTEGER(I4B), INTENT(IN) :: n
    !! number of coefficients
    REAL(DFP) :: ans(0:n - 1, 1:3)
    !! `ans(:,1)` is `a`, `ans(:,2)` is `b` and `ans(:,3)` is `c`
  END FUNCTION Orthopol_GetRecurrenceCoeff2
END INTERFACE

!----------------------------------------------------------------------------
!                                                           GetAlpha@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-17
! summary: Returns the recurrence coefficient alpha of monic polynomials
!
! This function returns `alpha_n` of the monic recurrence.
! The result is always zero, because the weight function is even.
!
! Formula:
!   $$ \pi_{k+1} = (x - \alpha_k) \pi_k - \beta_k \pi_{k-1} $$
!
! Examples
!
! - [test 1](|classes|Ultraspherical1D/examples/GetAlpha_test_1.F90)
!
! See also: [[Orthopol_GetBeta]], [[Orthopol_GetRecurrenceCoeff]]

INTERFACE
  MODULE PURE FUNCTION Orthopol_GetAlpha(obj, n) RESULT(ans)
    CLASS(UltrasphericalSpace1D_), INTENT(IN) :: obj
    !! the space
    INTEGER(I4B), INTENT(IN) :: n
    !! index of the coefficient; the result does not depend on it
    REAL(DFP) :: ans
    !! the value of `alpha_n`, always zero
  END FUNCTION Orthopol_GetAlpha
END INTERFACE

!----------------------------------------------------------------------------
!                                                           GetBeta@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-17
! summary: Returns the recurrence coefficient beta of monic polynomials
!
! This function returns `beta_n` of the monic recurrence.
! For `n = 0`, it returns the integral of the weight function.
! For `n >= 1`, it returns the ratio of the squared norms of the monic
! polynomials of degree `n` and `n - 1`.
!
! Formula:
!   $$ \pi_{k+1} = (x - \alpha_k) \pi_k - \beta_k \pi_{k-1} $$
!
! Examples
!
! - [test 1](|classes|Ultraspherical1D/examples/GetBeta_test_1.F90)
!
! See also: [[Orthopol_GetAlpha]], [[Orthopol_GetRecurrenceCoeff]]

INTERFACE
  MODULE PURE FUNCTION Orthopol_GetBeta(obj, n) RESULT(ans)
    CLASS(UltrasphericalSpace1D_), INTENT(IN) :: obj
    !! the space
    INTEGER(I4B), INTENT(IN) :: n
    !! index of the coefficient, `n >= 0`
    REAL(DFP) :: ans
    !! the value of `beta_n`
  END FUNCTION Orthopol_GetBeta
END INTERFACE

!----------------------------------------------------------------------------
!                                                   GetLeadingCoeff@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-17
! summary: Returns the leading coefficient of the polynomial of degree n
!
! This function returns the coefficient of `x^n` in the ultraspherical
! polynomial of degree `n`.
!
! @note
! This function does not support `lambda = 0`.
! @endnote
!
! Formula:
!   $$ k_n = \frac{2^n\,\Gamma(n+\lambda)}{n!\,\Gamma(\lambda)} $$
!
! Examples
!
! - [test 1](|classes|Ultraspherical1D/examples/GetLeadingCoeff_test_1.F90)
!
! See also: [[Orthopol_GetLeadingCoeffRatio]]

INTERFACE
  MODULE PURE FUNCTION Orthopol_GetLeadingCoeff(obj, n) RESULT(ans)
    CLASS(UltrasphericalSpace1D_), INTENT(IN) :: obj
    !! the space
    INTEGER(I4B), INTENT(IN) :: n
    !! degree of the polynomial, `n >= 0`
    REAL(DFP) :: ans
    !! the coefficient of `x^n`
  END FUNCTION Orthopol_GetLeadingCoeff
END INTERFACE

!----------------------------------------------------------------------------
!                                               GetLeadingCoeffRatio@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-17
! summary: Returns the ratio of the leading coefficients of degree n+1 and n
!
! This function returns `k_{n+1} / k_n`.
! Here `k_j` is the leading coefficient of the polynomial of degree `j`.
!
! Formula:
!   $$ \frac{k_{n+1}}{k_n} = \frac{2(n+\lambda)}{n+1} $$
!
! Examples
!
! - [test 1](|classes|Ultraspherical1D/examples/GetLeadingCoeffRatio_test_1.F90)
!
! See also: [[Orthopol_GetLeadingCoeff]]

INTERFACE
  MODULE PURE FUNCTION Orthopol_GetLeadingCoeffRatio(obj, n) RESULT(ans)
    CLASS(UltrasphericalSpace1D_), INTENT(IN) :: obj
    !! the space
    INTEGER(I4B), INTENT(IN) :: n
    !! degree in the denominator, `n >= 0`
    REAL(DFP) :: ans
    !! the ratio `k_{n+1} / k_n`
  END FUNCTION Orthopol_GetLeadingCoeffRatio
END INTERFACE

!----------------------------------------------------------------------------
!                                                        GetNormSqr@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-17
! summary: Returns the squared norm of the polynomial of degree n
!
! This function returns the squared norm `h_n` of the polynomial of
! degree `n`.
! The norm uses the weight function `(1 - x^2)^(lambda - 1/2)`.
!
! @note
! This function does not support `lambda = 0`.
! @endnote
!
! Formula:
!   $$ h_n = \int_{-1}^{1} C_n^{\lambda}(x)^2 w(x)\,dx $$
!
! Examples
!
! - [test 1](|classes|Ultraspherical1D/examples/GetNormSqr_test_1.F90)
!
! See also: [[Orthopol_GetNormSqr2]], [[Orthopol_GetNormSqrRatio]]

INTERFACE
  MODULE PURE FUNCTION Orthopol_GetNormSqr(obj, n) RESULT(ans)
    CLASS(UltrasphericalSpace1D_), INTENT(IN) :: obj
    !! the space
    INTEGER(I4B), INTENT(IN) :: n
    !! degree of the polynomial, `n >= 0`
    REAL(DFP) :: ans
    !! the squared norm `h_n`
  END FUNCTION Orthopol_GetNormSqr
END INTERFACE

!----------------------------------------------------------------------------
!                                                        GetNormSqr2@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-17
! summary: Returns the squared norms of the polynomials of degree 0 to n
!
! This function returns the squared norms `h_0, h_1, ..., h_n`.
! The norm uses the weight function `(1 - x^2)^(lambda - 1/2)`.
!
! @note
! This function does not support `lambda = 0`.
! @endnote
!
! Examples
!
! - [test 1](|classes|Ultraspherical1D/examples/GetNormSqr2_test_1.F90)
!
! See also: [[Orthopol_GetNormSqr]], [[Orthopol_GetNormSqrRatio]]

INTERFACE
  MODULE PURE FUNCTION Orthopol_GetNormSqr2(obj, n) RESULT(ans)
    CLASS(UltrasphericalSpace1D_), INTENT(IN) :: obj
    !! the space
    INTEGER(I4B), INTENT(IN) :: n
    !! highest degree, `n >= 0`
    REAL(DFP) :: ans(0:n)
    !! the squared norms, `ans(j)` is `h_j`
  END FUNCTION Orthopol_GetNormSqr2
END INTERFACE

!----------------------------------------------------------------------------
!                                                   GetNormSqrRatio@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-17
! summary: Returns the ratio of the squared norms of degree n+1 and n
!
! This function returns `h_{n+1} / h_n`.
! Here `h_j` is the squared norm of the polynomial of degree `j`.
!
! @note
! This function does not support `lambda = 0`.
! @endnote
!
! Formula:
!   $$ \frac{h_{n+1}}{h_n}
!   = \frac{(n+\lambda)(n+2\lambda)}{(n+1)(n+\lambda+1)} $$
!
! Examples
!
! - [test 1](|classes|Ultraspherical1D/examples/GetNormSqrRatio_test_1.F90)
!
! See also: [[Orthopol_GetNormSqr]], [[Orthopol_GetNormSqr2]]

INTERFACE
  MODULE PURE FUNCTION Orthopol_GetNormSqrRatio(obj, n) RESULT(ans)
    CLASS(UltrasphericalSpace1D_), INTENT(IN) :: obj
    !! the space
    INTEGER(I4B), INTENT(IN) :: n
    !! degree in the denominator, `n >= 0`
    REAL(DFP) :: ans
    !! the ratio `h_{n+1} / h_n`
  END FUNCTION Orthopol_GetNormSqrRatio
END INTERFACE

!----------------------------------------------------------------------------
!                                                          GetZeros@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-17
! summary: Returns the zeros of the polynomial of degree n
!
! This function returns the `n` zeros of the polynomial of degree `n`.
! The zeros are in increasing order.
! They are also the points of the Gauss rule with `n` points.
!
! Examples
!
! - [test 1](|classes|Ultraspherical1D/examples/GetZeros_test_1.F90)
!
! See also: [[Orthopol_GetQuadrature]]

INTERFACE
  MODULE FUNCTION Orthopol_GetZeros(obj, n) RESULT(ans)
    CLASS(UltrasphericalSpace1D_), INTENT(IN) :: obj
    !! the space
    INTEGER(I4B), INTENT(IN) :: n
    !! degree of the polynomial, `n >= 1`
    REAL(DFP) :: ans(n)
    !! the zeros, in increasing order
  END FUNCTION Orthopol_GetZeros
END INTERFACE

!----------------------------------------------------------------------------
!                                                     GetQuadrature@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-17
! summary: Returns the quadrature points and weights of the space
!
! This function returns `n` quadrature points and their weights.
! The argument `quadType` selects the rule.
! The points are in increasing order.
! The weights include the weight function `(1 - x^2)^(lambda - 1/2)`.
!
! The Radau and Lobatto rules include the end points of `[-1, 1]` in
! the `n` points.
! The Lobatto rule needs `n >= 2`.
!
! @note
! For an unsupported `quadType`, the function prints an error and
! returns zeros.
! @endnote
!
! Formula:
!   $$ \int_{-1}^{1} f(x)\,w(x)\,dx \approx \sum_i w_i f(x_i) $$
!
! Examples
!
! - [test 1](|classes|Ultraspherical1D/examples/GetQuadrature_test_1.F90)
!
! See also: [[Orthopol_GetZeros]]

INTERFACE
  MODULE FUNCTION Orthopol_GetQuadrature(obj, n, quadType) RESULT(ans)
    CLASS(UltrasphericalSpace1D_), INTENT(IN) :: obj
    !! the space
    INTEGER(I4B), INTENT(IN) :: n
    !! number of points
    INTEGER(I4B), INTENT(IN) :: quadType
    !! type of the rule: `Gauss`, `GaussRadauLeft`, `GaussRadauRight`,
    !! `GaussRadau` or `GaussLobatto`
    REAL(DFP) :: ans(n, 2)
    !! `ans(:, 1)` holds the points and `ans(:, 2)` holds the weights
  END FUNCTION Orthopol_GetQuadrature
END INTERFACE

!----------------------------------------------------------------------------
!                                                          EvalAll@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-17
! summary: Evaluates the polynomials of degree 0 to n at a single point
!
! This function evaluates all polynomials from degree 0 to degree `n`
! at the point `x`.
! Call it through the generic name `EvalAll` with a scalar `x`.
!
! Formula:
!   $$ ans_{j+1} = C_j^{\lambda}(x), \quad 0 \le j \le n $$
!
! Examples
!
! - [test 1](|classes|Ultraspherical1D/examples/EvalAll_test_1.F90)
!
! See also: [[Orthopol_EvalAll2]]

INTERFACE
  MODULE PURE FUNCTION Orthopol_EvalAll1(obj, n, x) RESULT(ans)
    CLASS(UltrasphericalSpace1D_), INTENT(IN) :: obj
    !! the space
    INTEGER(I4B), INTENT(IN) :: n
    !! highest degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: x
    !! point of evaluation
    REAL(DFP) :: ans(n + 1)
    !! the values, `ans(j + 1)` is the polynomial of degree `j` at `x`
  END FUNCTION Orthopol_EvalAll1
END INTERFACE

!----------------------------------------------------------------------------
!                                                          EvalAll@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-17
! summary: Evaluates the polynomials of degree 0 to n at several points
!
! This function evaluates all polynomials from degree 0 to degree `n`
! at each point of `x`.
! Call it through the generic name `EvalAll` with an array `x`.
!
! Changes:
!   - 2026-12-16: The function now sets the returned values
!
! Formula:
!   $$ ans_{i,j+1} = C_j^{\lambda}(x_i), \quad 0 \le j \le n $$
!
! Examples
!
! - [test 1](|classes|Ultraspherical1D/examples/EvalAll_test_1.F90)
! - [test 2](|classes|Ultraspherical1D/examples/EvalAll_test_2.F90)
!   with several points
!
! See also: [[Orthopol_EvalAll1]]

INTERFACE
  MODULE PURE FUNCTION Orthopol_EvalAll2(obj, n, x) RESULT(ans)
    CLASS(UltrasphericalSpace1D_), INTENT(IN) :: obj
    !! the space
    INTEGER(I4B), INTENT(IN) :: n
    !! highest degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: x(:)
    !! points of evaluation
    REAL(DFP) :: ans(SIZE(x), n + 1)
    !! the values, `ans(i, j + 1)` is the polynomial of degree `j`
    !! at `x(i)`
  END FUNCTION Orthopol_EvalAll2
END INTERFACE

!----------------------------------------------------------------------------
!                                                          Eval@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-17
! summary: Evaluates the polynomial of degree n at a single point
!
! This function evaluates the polynomial of degree `n` at the point `x`.
! Call it through the generic name `Eval` with a scalar `x`.
!
! Formula:
!   $$ ans = C_n^{\lambda}(x) $$
!
! Examples
!
! - [test 1](|classes|Ultraspherical1D/examples/Eval_test_1.F90)
!
! See also: [[Orthopol_Eval2]]

INTERFACE
  MODULE PURE FUNCTION Orthopol_Eval1(obj, n, x) RESULT(ans)
    CLASS(UltrasphericalSpace1D_), INTENT(IN) :: obj
    !! the space
    INTEGER(I4B), INTENT(IN) :: n
    !! degree of the polynomial, `n >= 0`
    REAL(DFP), INTENT(IN) :: x
    !! point of evaluation
    REAL(DFP) :: ans
    !! value of the polynomial of degree `n` at `x`
  END FUNCTION Orthopol_Eval1
END INTERFACE

!----------------------------------------------------------------------------
!                                                          Eval@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-17
! summary: Evaluates the polynomial of degree n at several points
!
! This function evaluates the polynomial of degree `n` at each point
! of `x`.
! Call it through the generic name `Eval` with an array `x`.
!
! Formula:
!   $$ ans_i = C_n^{\lambda}(x_i) $$
!
! Examples
!
! - [test 1](|classes|Ultraspherical1D/examples/Eval_test_1.F90)
!
! See also: [[Orthopol_Eval1]]

INTERFACE
  MODULE PURE FUNCTION Orthopol_Eval2(obj, n, x) RESULT(ans)
    CLASS(UltrasphericalSpace1D_), INTENT(IN) :: obj
    !! the space
    INTEGER(I4B), INTENT(IN) :: n
    !! degree of the polynomial, `n >= 0`
    REAL(DFP), INTENT(IN) :: x(:)
    !! points of evaluation
    REAL(DFP) :: ans(SIZE(x))
    !! the values, `ans(i)` is the polynomial of degree `n` at `x(i)`
  END FUNCTION Orthopol_Eval2
END INTERFACE

!----------------------------------------------------------------------------
!                                                          EvalSum@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-17
! summary: Evaluates a finite series of polynomials at a single point
!
! This function sums the polynomials of degree 0 to `n`, each weighted
! by its coefficient in `coeff`, at the point `x`.
! Call it through the generic name `EvalSum` with a scalar `x`.
!
! Formula:
!   $$ ans = \sum_{j=0}^{n} coeff_j \, C_j^{\lambda}(x) $$
!
! Examples
!
! - [test 1](|classes|Ultraspherical1D/examples/EvalSum_test_1.F90)
!
! See also: [[Orthopol_EvalSum2]]

INTERFACE
  MODULE PURE FUNCTION Orthopol_EvalSum1(obj, n, x, coeff) RESULT(ans)
    CLASS(UltrasphericalSpace1D_), INTENT(IN) :: obj
    !! the space
    INTEGER(I4B), INTENT(IN) :: n
    !! highest degree of the series, `n >= 0`
    REAL(DFP), INTENT(IN) :: x
    !! point of evaluation
    REAL(DFP), INTENT(IN) :: coeff(0:n)
    !! coefficients of the series, `coeff(j)` multiplies degree `j`
    REAL(DFP) :: ans
    !! value of the series at `x`
  END FUNCTION Orthopol_EvalSum1
END INTERFACE

!----------------------------------------------------------------------------
!                                                          EvalSum@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-17
! summary: Evaluates a finite series of polynomials at several points
!
! This function sums the polynomials of degree 0 to `n`, each weighted
! by its coefficient in `coeff`, at each point of `x`.
! Call it through the generic name `EvalSum` with an array `x`.
!
! Formula:
!   $$ ans_i = \sum_{j=0}^{n} coeff_j \, C_j^{\lambda}(x_i) $$
!
! Examples
!
! - [test 1](|classes|Ultraspherical1D/examples/EvalSum_test_1.F90)
!
! See also: [[Orthopol_EvalSum1]]

INTERFACE
  MODULE PURE FUNCTION Orthopol_EvalSum2(obj, n, x, coeff) RESULT(ans)
    CLASS(UltrasphericalSpace1D_), INTENT(IN) :: obj
    !! the space
    INTEGER(I4B), INTENT(IN) :: n
    !! highest degree of the series, `n >= 0`
    REAL(DFP), INTENT(IN) :: x(:)
    !! points of evaluation
    REAL(DFP), INTENT(IN) :: coeff(0:n)
    !! coefficients of the series, `coeff(j)` multiplies degree `j`
    REAL(DFP) :: ans(SIZE(x))
    !! the values, `ans(i)` is the series at `x(i)`
  END FUNCTION Orthopol_EvalSum2
END INTERFACE

!----------------------------------------------------------------------------
!                                                   GradientEvalAll@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-17
! summary: Evaluates the gradients of the polynomials of degree 0 to n
!   at a single point
!
! This function evaluates the derivatives of all polynomials from
! degree 0 to degree `n` at the point `x`.
! Call it through the generic name `GradientEvalAll` with a scalar `x`.
!
! Formula:
!   $$ ans_{j+1} = \frac{d C_j^{\lambda}}{dx}(x), \quad 0 \le j \le n $$
!
! Examples
!
! - [test 1](|classes|Ultraspherical1D/examples/GradientEvalAll_test_1.F90)
!
! See also: [[Orthopol_GradientEvalAll2]]

INTERFACE
  MODULE PURE FUNCTION Orthopol_GradientEvalAll1(obj, n, x) RESULT(ans)
    CLASS(UltrasphericalSpace1D_), INTENT(IN) :: obj
    !! the space
    INTEGER(I4B), INTENT(IN) :: n
    !! highest degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: x
    !! point of evaluation
    REAL(DFP) :: ans(n + 1)
    !! the derivatives, `ans(j + 1)` is for the polynomial of degree `j`
  END FUNCTION Orthopol_GradientEvalAll1
END INTERFACE

!----------------------------------------------------------------------------
!                                                    GradientEvalAll@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-17
! summary: Evaluates the gradients of the polynomials of degree 0 to n
!   at several points
!
! This function evaluates the derivatives of all polynomials from
! degree 0 to degree `n` at each point of `x`.
! Call it through the generic name `GradientEvalAll` with an array `x`.
!
! Formula:
!   $$ ans_{i,j+1} = \frac{d C_j^{\lambda}}{dx}(x_i), \quad 0 \le j \le n $$
!
! Examples
!
! - [test 1](|classes|Ultraspherical1D/examples/GradientEvalAll_test_1.F90)
!
! See also: [[Orthopol_GradientEvalAll1]]

INTERFACE
  MODULE PURE FUNCTION Orthopol_GradientEvalAll2(obj, n, x) RESULT(ans)
    CLASS(UltrasphericalSpace1D_), INTENT(IN) :: obj
    !! the space
    INTEGER(I4B), INTENT(IN) :: n
    !! highest degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: x(:)
    !! points of evaluation
    REAL(DFP) :: ans(SIZE(x), n + 1)
    !! the derivatives, `ans(i, j + 1)` is for the polynomial of
    !! degree `j` at `x(i)`
  END FUNCTION Orthopol_GradientEvalAll2
END INTERFACE

!----------------------------------------------------------------------------
!                                                      GradientEval@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-17
! summary: Evaluates the gradient of the polynomial of degree n
!   at a single point
!
! This function evaluates the derivative of the polynomial of degree `n`
! at the point `x`.
! Call it through the generic name `GradientEval` with a scalar `x`.
!
! Formula:
!   $$ ans = \frac{d C_n^{\lambda}}{dx}(x) $$
!
! Examples
!
! - [test 1](|classes|Ultraspherical1D/examples/GradientEval_test_1.F90)
!
! See also: [[Orthopol_GradientEval2]]

INTERFACE
  MODULE PURE FUNCTION Orthopol_GradientEval1(obj, n, x) RESULT(ans)
    CLASS(UltrasphericalSpace1D_), INTENT(IN) :: obj
    !! the space
    INTEGER(I4B), INTENT(IN) :: n
    !! degree of the polynomial, `n >= 0`
    REAL(DFP), INTENT(IN) :: x
    !! point of evaluation
    REAL(DFP) :: ans
    !! derivative of the polynomial of degree `n` at `x`
  END FUNCTION Orthopol_GradientEval1
END INTERFACE

!----------------------------------------------------------------------------
!                                                       GradientEval@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-17
! summary: Evaluates the gradient of the polynomial of degree n
!   at several points
!
! This function evaluates the derivative of the polynomial of degree `n`
! at each point of `x`.
! Call it through the generic name `GradientEval` with an array `x`.
!
! Formula:
!   $$ ans_i = \frac{d C_n^{\lambda}}{dx}(x_i) $$
!
! Examples
!
! - [test 1](|classes|Ultraspherical1D/examples/GradientEval_test_1.F90)
!
! See also: [[Orthopol_GradientEval1]]

INTERFACE
  MODULE PURE FUNCTION Orthopol_GradientEval2(obj, n, x) RESULT(ans)
    CLASS(UltrasphericalSpace1D_), INTENT(IN) :: obj
    !! the space
    INTEGER(I4B), INTENT(IN) :: n
    !! degree of the polynomial, `n >= 0`
    REAL(DFP), INTENT(IN) :: x(:)
    !! points of evaluation
    REAL(DFP) :: ans(SIZE(x))
    !! the derivatives, `ans(i)` is the value at `x(i)`
  END FUNCTION Orthopol_GradientEval2
END INTERFACE

!----------------------------------------------------------------------------
!                                                    GradientEvalSum@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-17
! summary: Evaluates the gradient of a finite series at a single point
!
! This function evaluates the derivative of the series of polynomials
! of degree 0 to `n`, weighted by `coeff`, at the point `x`.
! Call it through the generic name `GradientEvalSum` with a scalar `x`.
!
! Formula:
!   $$ ans = \sum_{j=0}^{n} coeff_j \,
!      \frac{d C_j^{\lambda}}{dx}(x) $$
!
! Examples
!
! - [test 1](|classes|Ultraspherical1D/examples/GradientEvalSum_test_1.F90)
!
! See also: [[Orthopol_GradientEvalSum2]]

INTERFACE
  MODULE PURE FUNCTION Orthopol_GradientEvalSum1(obj, n, x, coeff) RESULT(ans)
    CLASS(UltrasphericalSpace1D_), INTENT(IN) :: obj
    !! the space
    INTEGER(I4B), INTENT(IN) :: n
    !! highest degree of the series, `n >= 0`
    REAL(DFP), INTENT(IN) :: x
    !! point of evaluation
    REAL(DFP), INTENT(IN) :: coeff(0:n)
    !! coefficients of the series, `coeff(j)` multiplies degree `j`
    REAL(DFP) :: ans
    !! derivative of the series at `x`
  END FUNCTION Orthopol_GradientEvalSum1
END INTERFACE

!----------------------------------------------------------------------------
!                                                    GradientEvalSum@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-17
! summary: Evaluates the gradient of a finite series at several points
!
! This function evaluates the derivative of the series of polynomials
! of degree 0 to `n`, weighted by `coeff`, at every point of `x`.
! Call it through the generic name `GradientEvalSum` with an array `x`.
!
! Formula:
!   $$ ans_i = \sum_{j=0}^{n} coeff_j \,
!      \frac{d C_j^{\lambda}}{dx}(x_i) $$
!
! Examples
!
! - [test 1](|classes|Ultraspherical1D/examples/GradientEvalSum_test_1.F90)
!
! See also: [[Orthopol_GradientEvalSum1]]

INTERFACE
  MODULE PURE FUNCTION Orthopol_GradientEvalSum2(obj, n, x, coeff) RESULT(ans)
    CLASS(UltrasphericalSpace1D_), INTENT(IN) :: obj
    !! the space
    INTEGER(I4B), INTENT(IN) :: n
    !! highest degree of the series, `n >= 0`
    REAL(DFP), INTENT(IN) :: x(:)
    !! points of evaluation
    REAL(DFP), INTENT(IN) :: coeff(0:n)
    !! coefficients of the series, `coeff(j)` multiplies degree `j`
    REAL(DFP) :: ans(SIZE(x))
    !! derivatives of the series, `ans(i)` is the value at `x(i)`
  END FUNCTION Orthopol_GradientEvalSum2
END INTERFACE

!----------------------------------------------------------------------------
!                                                    GradientEvalSum@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-17
! summary: Evaluates a derivative of a finite series at a single point
!
! This function evaluates the `k`-th derivative of the series of
! polynomials of degree 0 to `n`, weighted by `coeff`, at the point `x`.
! Call it through the generic name `GradientEvalSum` with a scalar `x`
! and the order `k`.
!
! Formula:
!   $$ ans = \sum_{j=0}^{n} coeff_j \,
!      \frac{d^k C_j^{\lambda}}{dx^k}(x) $$
!
! Examples
!
! - [test 1](|classes|Ultraspherical1D/examples/GradientEvalSum_test_1.F90)
!
! See also: [[Orthopol_GradientEvalSum1]], [[Orthopol_GradientEvalSum4]]

INTERFACE
  MODULE PURE FUNCTION Orthopol_GradientEvalSum3(obj, n, x, coeff, k) &
    & RESULT(ans)
    CLASS(UltrasphericalSpace1D_), INTENT(IN) :: obj
    !! the space
    INTEGER(I4B), INTENT(IN) :: n
    !! highest degree of the series, `n >= 0`
    REAL(DFP), INTENT(IN) :: x
    !! point of evaluation
    REAL(DFP), INTENT(IN) :: coeff(0:n)
    !! coefficients of the series, `coeff(j)` multiplies degree `j`
    INTEGER(I4B), INTENT(IN) :: k
    !! order of the derivative, `k >= 0`
    REAL(DFP) :: ans
    !! `k`-th derivative of the series at `x`
  END FUNCTION Orthopol_GradientEvalSum3
END INTERFACE

!----------------------------------------------------------------------------
!                                                    GradientEvalSum@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-17
! summary: Evaluates a derivative of a finite series at several points
!
! This function evaluates the `k`-th derivative of a series at every
! point of `x`.
! The series sums the polynomials of degree 0 to `n`, weighted by
! `coeff`.
! Call it through the generic name `GradientEvalSum` with an array `x`
! and the order `k`.
!
! Formula:
!   $$ ans_i = \sum_{j=0}^{n} coeff_j \,
!      \frac{d^k C_j^{\lambda}}{dx^k}(x_i) $$
!
! Examples
!
! - [test 1](|classes|Ultraspherical1D/examples/GradientEvalSum_test_1.F90)
!
! See also: [[Orthopol_GradientEvalSum2]], [[Orthopol_GradientEvalSum3]]

INTERFACE
  MODULE PURE FUNCTION Orthopol_GradientEvalSum4(obj, n, x, coeff, k) &
    & RESULT(ans)
    CLASS(UltrasphericalSpace1D_), INTENT(IN) :: obj
    !! the space
    INTEGER(I4B), INTENT(IN) :: n
    !! highest degree of the series, `n >= 0`
    REAL(DFP), INTENT(IN) :: x(:)
    !! points of evaluation
    REAL(DFP), INTENT(IN) :: coeff(0:n)
    !! coefficients of the series, `coeff(j)` multiplies degree `j`
    INTEGER(I4B), INTENT(IN) :: k
    !! order of the derivative, `k >= 0`
    REAL(DFP) :: ans(SIZE(x))
    !! `k`-th derivatives, `ans(i)` is the value at `x(i)`
  END FUNCTION Orthopol_GradientEvalSum4
END INTERFACE

!----------------------------------------------------------------------------
!                                                          Transform@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-13
! summary: Discrete ultraspherical transform of nodal values
!
! This function converts nodal values at quadrature points into modal
! coefficients of the polynomials of degree 0 to `n`.
! Call it through the generic name `Transform` with nodal values.
!
! The points `x` and the weights `w` must belong to the quadrature
! rule given by `quadType`.
!
! Examples
!
! - [test 1](|classes|Ultraspherical1D/examples/Transform_test_1.F90)
!
! See also: [[Orthopol_Transform2]], [[Orthopol_InvTransform1]]

INTERFACE
  MODULE PURE FUNCTION Orthopol_Transform1(obj, n, coeff, x, w, quadType) &
    & RESULT(ans)
    CLASS(UltrasphericalSpace1D_), INTENT(IN) :: obj
    !! the space
    INTEGER(I4B), INTENT(IN) :: n
    !! highest degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: coeff(0:n)
    !! nodal values at the quadrature points
    REAL(DFP), INTENT(IN) :: x(0:n)
    !! quadrature points
    REAL(DFP), INTENT(IN) :: w(0:n)
    !! quadrature weights
    INTEGER(I4B), INTENT(IN) :: quadType
    !! quadrature type: `Gauss`, `GaussLobatto`, `GaussRadauLeft`
    !! or `GaussRadauRight`
    REAL(DFP) :: ans(0:n)
    !! modal coefficients, `ans(j)` belongs to degree `j`
  END FUNCTION Orthopol_Transform1
END INTERFACE

!----------------------------------------------------------------------------
!                                                         Transform@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-13
! summary: Discrete ultraspherical transform of a function
!
! This function samples `f` on the interval `[x1, x2]` and returns the
! modal coefficients of the polynomials of degree 0 to `n`.
! Call it through the generic name `Transform` with a function.
!
! Examples
!
! - [test 1](|classes|Ultraspherical1D/examples/Transform_test_1.F90)
!
! See also: [[Orthopol_Transform1]]

INTERFACE
  MODULE FUNCTION Orthopol_Transform2(obj, n, f, quadType, x1, x2) &
    RESULT(ans)
    CLASS(UltrasphericalSpace1D_), INTENT(IN) :: obj
    !! the space
    INTEGER(I4B), INTENT(IN) :: n
    !! highest degree, `n >= 0`
    PROCEDURE(iface_1DFunction), POINTER, INTENT(IN) :: f
    !! function of one variable to transform
    INTEGER(I4B), INTENT(IN) :: quadType
    !! quadrature type: `Gauss`, `GaussLobatto`, `GaussRadauLeft`
    !! or `GaussRadauRight`
    REAL(DFP) :: ans(0:n)
    !! modal coefficients, `ans(j)` belongs to degree `j`
    REAL(DFP), INTENT(IN) :: x1, x2
    !! ends of the sampling interval for `f`
  END FUNCTION Orthopol_Transform2
END INTERFACE

!----------------------------------------------------------------------------
!                                                      InvTransform@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-13
! summary: Inverse ultraspherical transform at a single point
!
! This function sums the polynomials of degree 0 to `n`, weighted by
! the modal coefficients `coeff`, at the point `x`.
! Call it through the generic name `InvTransform` with a scalar `x`.
!
! Examples
!
! - [test 1](|classes|Ultraspherical1D/examples/InvTransform_test_1.F90)
!
! See also: [[Orthopol_InvTransform2]], [[Orthopol_Transform1]]

INTERFACE
  MODULE PURE FUNCTION Orthopol_InvTransform1(obj, n, coeff, x) &
    & RESULT(ans)
    CLASS(UltrasphericalSpace1D_), INTENT(IN) :: obj
    !! the space
    INTEGER(I4B), INTENT(IN) :: n
    !! highest degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: coeff(0:n)
    !! modal coefficients, `coeff(j)` belongs to degree `j`
    REAL(DFP), INTENT(IN) :: x
    !! point in physical space
    REAL(DFP) :: ans
    !! value at `x`
  END FUNCTION Orthopol_InvTransform1
END INTERFACE

!----------------------------------------------------------------------------
!                                                      InvTransform@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-13
! summary: Inverse ultraspherical transform at several points
!
! This function sums the polynomials of degree 0 to `n`, weighted by
! the modal coefficients `coeff`, at every point of `x`.
! Call it through the generic name `InvTransform` with an array `x`.
!
! Examples
!
! - [test 1](|classes|Ultraspherical1D/examples/InvTransform_test_1.F90)
!
! See also: [[Orthopol_InvTransform1]]

INTERFACE
  MODULE PURE FUNCTION Orthopol_InvTransform2(obj, n, coeff, x) &
    & RESULT(ans)
    CLASS(UltrasphericalSpace1D_), INTENT(IN) :: obj
    !! the space
    INTEGER(I4B), INTENT(IN) :: n
    !! highest degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: coeff(0:n)
    !! modal coefficients, `coeff(j)` belongs to degree `j`
    REAL(DFP), INTENT(IN) :: x(:)
    !! points in physical space
    REAL(DFP) :: ans(SIZE(x))
    !! values, `ans(i)` is the value at `x(i)`
  END FUNCTION Orthopol_InvTransform2
END INTERFACE

!----------------------------------------------------------------------------
!                                                      GradientCoeff@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-13
! summary: Returns the modal coefficients of the gradient of an expansion
!
! This function takes the modal coefficients of an expansion in the
! polynomials of degree 0 to `n`. It returns the modal coefficients of
! the first derivative of that expansion.
!
! Formula:
!   $$ \sum_{j=0}^{n} d_j p_j(x) = \sum_{j=0}^{n} c_j p_j'(x) $$
!
! See also: [[Orthopol_Transform1]], [[Orthopol_DMatrix]]

INTERFACE
  MODULE PURE FUNCTION Orthopol_GradientCoeff(obj, n, coeff) RESULT(ans)
    CLASS(UltrasphericalSpace1D_), INTENT(IN) :: obj
    !! the space
    INTEGER(I4B), INTENT(IN) :: n
    !! highest degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: coeff(0:n)
    !! modal coefficients of the expansion, for example from `Transform`
    REAL(DFP) :: ans(0:n)
    !! modal coefficients of the gradient
  END FUNCTION Orthopol_GradientCoeff
END INTERFACE

!----------------------------------------------------------------------------
!                                                            DMatrix@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-13
! summary: Returns the differentiation matrix at the quadrature points
!
! This function returns the matrix `D` that maps nodal values at the
! quadrature points `x` to nodal values of the first derivative.
!
! Formula:
!   $$ f'(x_i) = \sum_{j=0}^{n} D_{ij} f(x_j) $$
!
! See also: [[Orthopol_GradientCoeff]]

INTERFACE
  MODULE PURE FUNCTION Orthopol_DMatrix(obj, n, x, quadType) RESULT(ans)
    CLASS(UltrasphericalSpace1D_), INTENT(IN) :: obj
    !! the space
    INTEGER(I4B), INTENT(IN) :: n
    !! highest degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: x(0:n)
    !! quadrature points
    INTEGER(I4B), INTENT(IN) :: quadType
    !! quadrature type: `Gauss` or `GaussLobatto`
    REAL(DFP) :: ans(0:n, 0:n)
    !! differentiation matrix
  END FUNCTION Orthopol_DMatrix
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE UltrasphericalSpace1D_Class
