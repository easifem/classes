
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
! summary: Space of Jacobi polynomial is defined

MODULE JacobiSpace1D_Class
USE BaseType, ONLY: iface_1DFunction
USE String_Class, ONLY: String
USE GlobalData
USE AbstractOrthopolSpace1D_Class
USE ExceptionHandler_Class, ONLY: e
IMPLICIT NONE
PRIVATE

CHARACTER(LEN=*), PARAMETER :: modName = "JacobiSpace1D_Class"

!----------------------------------------------------------------------------
!                                                            JacobiSpace1D_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 3 Aug 2022
! summary: Space of Jacobi polynomials on `[-1, 1]`
!
! `JacobiSpace1D_` holds the Jacobi polynomials of all orders on the
! interval `[-1, 1]`. It extends `AbstractOrthopolSpace1D_`.
!
! The type adds the two shape parameters `alpha` and `beta` of the
! Jacobi weight. Both must be greater than -1. They default to 0, which
! gives the Legendre polynomials.
!
! Use [[JacobiSpace1D1]] or [[JacobiSpace1D_Pointer1]] to create an
! object.
!
! See also: [[Jacobi1D_]]

TYPE, EXTENDS(AbstractOrthopolSpace1D_) :: JacobiSpace1D_
  PRIVATE
  REAL(DFP) :: alpha = 0.0_DFP
    !! First Jacobi parameter, `alpha + 1 > 0`
  REAL(DFP) :: beta = 0.0_DFP
    !! Second Jacobi parameter, `beta + 1 > 0`
CONTAINS
  PRIVATE
  PROCEDURE, PUBLIC, PASS(obj) :: DEALLOCATE => Orthopol_Deallocate
    !! Deallocate
  PROCEDURE, PUBLIC, PASS(obj) :: GetParam => Orthopol_GetParam
    !! Returns alpha and beta
  PROCEDURE, PUBLIC, PASS(obj) :: Display => Orthopol_Display
    !! Display the content of Jacobi polynomial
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
  !! Zeros of Jacobi orthogonal polynomials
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
END TYPE JacobiSpace1D_

PUBLIC :: JacobiSpace1D_

!----------------------------------------------------------------------------
!                                                      JacobiSpace1DPointer_
!----------------------------------------------------------------------------

TYPE :: JacobiSpace1DPointer_
  CLASS(JacobiSpace1D_), POINTER :: ptr => NULL()
END TYPE JacobiSpace1DPointer_

PUBLIC :: JacobiSpace1DPointer_

!----------------------------------------------------------------------------
!                                                      JacobiSpace1D@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-04
! summary: Creates the space of Jacobi polynomials
!
! Returns a `JacobiSpace1D_` object with the parameters `alpha` and
! `beta`. The domain of the space is `[-1, 1]`.
!
! If `alpha` or `beta` is not greater than -1, the routine raises an
! error.
!
! Examples
!
! - [test 1](|classes|Jacobi1D/examples/JacobiSpace1D_test_1.F90)
!
! See also: [[JacobiSpace1D_Pointer1]]

INTERFACE
  MODULE FUNCTION JacobiSpace1D1(alpha, beta) RESULT(ans)
    REAL(DFP), INTENT(IN) :: alpha
    !! first Jacobi parameter, `alpha > -1.0`
    REAL(DFP), INTENT(IN) :: beta
    !! second Jacobi parameter, `beta > -1.0`
    TYPE(JacobiSpace1D_) :: ans
    !! the space of Jacobi polynomials
  END FUNCTION JacobiSpace1D1
END INTERFACE

INTERFACE JacobiSpace1D
  MODULE PROCEDURE JacobiSpace1D1
END INTERFACE JacobiSpace1D

PUBLIC :: JacobiSpace1D

!----------------------------------------------------------------------------
!                                              JacobiSpace1D_Pointer@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-04
! summary: Creates a pointer to the space of Jacobi polynomials
!
! Allocates a `JacobiSpace1D_` object with the parameters `alpha` and
! `beta`, and returns a pointer to it. The domain of the space is
! `[-1, 1]`.
!
! If `alpha` or `beta` is not greater than -1, the routine raises an
! error.
!
! @note
! The caller owns the pointer. Call `DEALLOCATE` on the object and then
! free the pointer when done.
! @endnote
!
! Examples
!
! - [test 1](|classes|Jacobi1D/examples/JacobiSpace1D_Pointer_test_1.F90)
!
! See also: [[JacobiSpace1D1]]

INTERFACE
  MODULE FUNCTION JacobiSpace1D_Pointer1(alpha, beta) &
    & RESULT(ans)
    REAL(DFP), INTENT(IN) :: alpha
    !! first Jacobi parameter, `alpha > -1.0`
    REAL(DFP), INTENT(IN) :: beta
    !! second Jacobi parameter, `beta > -1.0`
    CLASS(JacobiSpace1D_), POINTER :: ans
    !! pointer to the new space of Jacobi polynomials
  END FUNCTION JacobiSpace1D_Pointer1
END INTERFACE

INTERFACE JacobiSpace1D_Pointer
  MODULE PROCEDURE JacobiSpace1D_Pointer1
END INTERFACE JacobiSpace1D_Pointer

PUBLIC :: JacobiSpace1D_Pointer

!----------------------------------------------------------------------------
!                                                         Deallocate@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-04
! summary: Releases the data of the object
!
! Releases the data that the parent class holds. Then it sets `alpha`
! and `beta` to 0.
!
! Examples
!
! - [test 1](|classes|Jacobi1D/examples/Deallocate_test_1.F90)
!
! See also: [[Orthopol_Final]]

INTERFACE
  MODULE SUBROUTINE Orthopol_Deallocate(obj)
    CLASS(JacobiSpace1D_), INTENT(INOUT) :: obj
    !! the space of Jacobi polynomials
  END SUBROUTINE Orthopol_Deallocate
END INTERFACE

!----------------------------------------------------------------------------
!                                                              Final@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-04
! summary: Finalizer of `JacobiSpace1D_`
!
! The compiler calls this routine when a `JacobiSpace1D_` object ends.
! It ends when it goes out of scope or when you `DEALLOCATE` it.
! The routine then releases the data of the object.
!
! See also: [[Orthopol_Deallocate]]

INTERFACE
  MODULE SUBROUTINE Orthopol_Final(obj)
    TYPE(JacobiSpace1D_), INTENT(INOUT) :: obj
    !! the space of Jacobi polynomials
  END SUBROUTINE Orthopol_Final
END INTERFACE

!----------------------------------------------------------------------------
!                                                           GetParam@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-17
! summary: Returns the parameters of the Jacobi weight
!
! Returns `alpha` and `beta` of the space. They are the exponents in
! the weight `(1-x)^alpha (1+x)^beta`.
!
! Examples
!
! - [test 1](|classes|Jacobi1D/examples/GetParam_test_1.F90)

INTERFACE
  MODULE PURE FUNCTION Orthopol_GetParam(obj) RESULT(ans)
    CLASS(JacobiSpace1D_), INTENT(IN) :: obj
    !! the Jacobi space
    REAL(DFP) :: ans(2)
    !! `ans(1)` is `alpha` and `ans(2)` is `beta`
  END FUNCTION Orthopol_GetParam
END INTERFACE

!----------------------------------------------------------------------------
!                                                            Display@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-17
! summary: Displays the content of the space
!
! Prints `msg` and the content of the space. It then prints `alpha`
! and `beta`.
!
! Changes:
!   - 2026-12-15: `obj` has `INTENT(IN)`
!
! Examples
!
! - [test 1](|classes|Jacobi1D/examples/Display_test_1.F90)

INTERFACE
  MODULE SUBROUTINE Orthopol_Display(obj, msg, unitno)
    CLASS(JacobiSpace1D_), INTENT(IN) :: obj
    !! the Jacobi space
    CHARACTER(LEN=*), INTENT(IN) :: msg
    !! message printed before the content
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitno
    !! unit number of the output; if absent, the standard output
  END SUBROUTINE Orthopol_Display
END INTERFACE

!----------------------------------------------------------------------------
!                                                 GetRecurrenceCoeff@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-17
! summary: Returns the recurrence coefficients of monic polynomials
!
! Returns the first `n` coefficients of the monic three-term
! recurrence. Column 1 holds the alpha coefficients. Column 2 holds
! the beta coefficients.
!
! Rows start at index 0. The value `ans(0, 2)` is the integral of the
! weight over `[-1, 1]`. It is not a recurrence coefficient.
!
! Examples
!
! - [test 2](|classes|Jacobi1D/examples/GetRecurrenceCoeff_test_2.F90)
!
! See also: [[Orthopol_GetRecurrenceCoeff2]]

INTERFACE
  MODULE PURE FUNCTION Orthopol_GetRecurrenceCoeff(obj, n) RESULT(ans)
    CLASS(JacobiSpace1D_), INTENT(IN) :: obj
    !! the Jacobi space
    INTEGER(I4B), INTENT(IN) :: n
    !! number of rows, `n >= 1`
    REAL(DFP) :: ans(0:n - 1, 1:2)
    !! `ans(:, 1)` holds alpha and `ans(:, 2)` holds beta
  END FUNCTION Orthopol_GetRecurrenceCoeff
END INTERFACE

!----------------------------------------------------------------------------
!                                                GetRecurrenceCoeff2@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-17
! summary: Returns the standard three-term recurrence coefficients
!
! Returns the first `n` coefficients `A`, `B` and `C` of the standard
! recurrence of the Jacobi polynomials. Rows start at index 0.
!
! @note
! The recurrence never uses `C(0)`.
! @endnote
!
! Formula:
!   $$p_{j+1}=(A_j x+B_j)p_j-C_j p_{j-1}$$
!
! Examples
!
! - [test 1](|classes|Jacobi1D/examples/GetRecurrenceCoeff2_test_1.F90)
!
! See also: [[Orthopol_GetRecurrenceCoeff]]

INTERFACE
  MODULE PURE FUNCTION Orthopol_GetRecurrenceCoeff2(obj, n) RESULT(ans)
    CLASS(JacobiSpace1D_), INTENT(IN) :: obj
    !! the Jacobi space
    INTEGER(I4B), INTENT(IN) :: n
    !! number of rows, `n >= 1`
    REAL(DFP) :: ans(0:n - 1, 1:3)
    !! `ans(:, 1)` holds `A`, `ans(:, 2)` holds `B`, `ans(:, 3)` holds `C`
  END FUNCTION Orthopol_GetRecurrenceCoeff2
END INTERFACE

!----------------------------------------------------------------------------
!                                                           GetAlpha@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-17
! summary: Returns the recurrence coefficient alpha of monic polynomials
!
! Returns the coefficient `alpha_n` of the monic three-term recurrence.
!
! Formula:
!   $$\pi_{n+1}=(x-\alpha_n)\pi_n-\beta_n\pi_{n-1}$$
!
! Examples
!
! - [test 1](|classes|Jacobi1D/examples/GetAlpha_test_1.F90)
!
! See also: [[Orthopol_GetBeta]], [[Orthopol_GetRecurrenceCoeff]]

INTERFACE
  MODULE PURE FUNCTION Orthopol_GetAlpha(obj, n) RESULT(ans)
    CLASS(JacobiSpace1D_), INTENT(IN) :: obj
    !! the Jacobi space
    INTEGER(I4B), INTENT(IN) :: n
    !! index of the coefficient, `n >= 0`
    REAL(DFP) :: ans
    !! the coefficient `alpha_n`
  END FUNCTION Orthopol_GetAlpha
END INTERFACE

!----------------------------------------------------------------------------
!                                                           GetBeta@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-17
! summary: Returns the recurrence coefficient beta of monic polynomials
!
! Returns the coefficient `beta_n` of the monic three-term recurrence.
!
! For `n = 0`, the result is the integral of the weight over `[-1, 1]`.
! For `n >= 1`, it is the ratio of the squared norms of the monic
! polynomials of degree `n` and `n-1`.
!
! Examples
!
! - [test 1](|classes|Jacobi1D/examples/GetBeta_test_1.F90)
!
! See also: [[Orthopol_GetAlpha]], [[Orthopol_GetRecurrenceCoeff]]

INTERFACE
  MODULE PURE FUNCTION Orthopol_GetBeta(obj, n) RESULT(ans)
    CLASS(JacobiSpace1D_), INTENT(IN) :: obj
    !! the Jacobi space
    INTEGER(I4B), INTENT(IN) :: n
    !! index of the coefficient, `n >= 0`
    REAL(DFP) :: ans
    !! the coefficient `beta_n`
  END FUNCTION Orthopol_GetBeta
END INTERFACE

!----------------------------------------------------------------------------
!                                                   GetLeadingCoeff@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-17
! summary: Returns the leading coefficient of a Jacobi polynomial
!
! Returns the coefficient of `x^n` in the Jacobi polynomial of
! degree `n`.
!
! Examples
!
! - [test 1](|classes|Jacobi1D/examples/GetLeadingCoeff_test_1.F90)
!
! See also: [[Orthopol_GetLeadingCoeffRatio]]

INTERFACE
  MODULE PURE FUNCTION Orthopol_GetLeadingCoeff(obj, n) RESULT(ans)
    CLASS(JacobiSpace1D_), INTENT(IN) :: obj
    !! the Jacobi space
    INTEGER(I4B), INTENT(IN) :: n
    !! degree of the polynomial, `n >= 0`
    REAL(DFP) :: ans
    !! the leading coefficient of the polynomial of degree `n`
  END FUNCTION Orthopol_GetLeadingCoeff
END INTERFACE

!----------------------------------------------------------------------------
!                                               GetLeadingCoeffRatio@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-17
! summary: Returns the ratio of consecutive leading coefficients
!
! Returns the ratio of the leading coefficients of the Jacobi
! polynomials of degree `n+1` and `n`.
!
! Use it to avoid computing two large leading coefficients separately.
!
! Examples
!
! - [test 1](|classes|Jacobi1D/examples/GetLeadingCoeffRatio_test_1.F90)
!
! See also: [[Orthopol_GetLeadingCoeff]]

INTERFACE
  MODULE PURE FUNCTION Orthopol_GetLeadingCoeffRatio(obj, n) RESULT(ans)
    CLASS(JacobiSpace1D_), INTENT(IN) :: obj
    !! the Jacobi space
    INTEGER(I4B), INTENT(IN) :: n
    !! lower degree of the pair, `n >= 0`
    REAL(DFP) :: ans
    !! the ratio of the leading coefficients of degrees `n+1` and `n`
  END FUNCTION Orthopol_GetLeadingCoeffRatio
END INTERFACE

!----------------------------------------------------------------------------
!                                                        GetNormSqr@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-17
! summary: Returns the squared norm of a Jacobi polynomial
!
! Returns the weighted squared norm of the Jacobi polynomial of
! degree `n`. The weight is `(1-x)^alpha (1+x)^beta` on `[-1, 1]`.
!
! Examples
!
! - [test 1](|classes|Jacobi1D/examples/GetNormSqr_test_1.F90)
!
! See also: [[Orthopol_GetNormSqr2]]

INTERFACE
  MODULE PURE FUNCTION Orthopol_GetNormSqr(obj, n) RESULT(ans)
    CLASS(JacobiSpace1D_), INTENT(IN) :: obj
    !! the Jacobi space
    INTEGER(I4B), INTENT(IN) :: n
    !! degree of the polynomial, `n >= 0`
    REAL(DFP) :: ans
    !! the squared norm of the polynomial of degree `n`
  END FUNCTION Orthopol_GetNormSqr
END INTERFACE

!----------------------------------------------------------------------------
!                                                        GetNormSqr2@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-17
! summary: Returns the squared norms of Jacobi polynomials up to degree n
!
! Returns the weighted squared norms of the Jacobi polynomials of
! degree 0 to `n`. Entry `ans(j)` belongs to the degree `j`.
!
! Examples
!
! - [test 1](|classes|Jacobi1D/examples/GetNormSqr2_test_1.F90)
!
! See also: [[Orthopol_GetNormSqr]]

INTERFACE
  MODULE PURE FUNCTION Orthopol_GetNormSqr2(obj, n) RESULT(ans)
    CLASS(JacobiSpace1D_), INTENT(IN) :: obj
    !! the Jacobi space
    INTEGER(I4B), INTENT(IN) :: n
    !! highest degree, `n >= 0`
    REAL(DFP) :: ans(0:n)
    !! squared norms of the degrees 0 to `n`
  END FUNCTION Orthopol_GetNormSqr2
END INTERFACE

!----------------------------------------------------------------------------
!                                                   GetNormSqrRatio@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-17
! summary: Returns the ratio of squared norms of degree n+1 and n
!
! Returns the squared norm of the Jacobi polynomial of degree `n+1`
! divided by the squared norm of the polynomial of degree `n`.
! Both norms use the weight `(1-x)^alpha (1+x)^beta` on `[-1, 1]`.
!
! Examples
!
! - [test 1](|classes|Jacobi1D/examples/GetNormSqrRatio_test_1.F90)
!
! See also: [[Orthopol_GetNormSqr]]

INTERFACE
  MODULE PURE FUNCTION Orthopol_GetNormSqrRatio(obj, n) RESULT(ans)
    CLASS(JacobiSpace1D_), INTENT(IN) :: obj
    !! the Jacobi space
    INTEGER(I4B), INTENT(IN) :: n
    !! degree of the lower polynomial
    REAL(DFP) :: ans
    !! the ratio of the squared norms of degree `n+1` and `n`
  END FUNCTION Orthopol_GetNormSqrRatio
END INTERFACE

!----------------------------------------------------------------------------
!                                                          GetZeros@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-17
! summary: Returns the zeros of the Jacobi polynomial of degree n
!
! Returns the `n` zeros of the Jacobi polynomial of degree `n`.
! These are the points of the Gauss rule for the Jacobi weight.
!
! Examples
!
! - [test 1](|classes|Jacobi1D/examples/GetZeros_test_1.F90)
!
! See also: [[Orthopol_GetQuadrature]]

INTERFACE
  MODULE FUNCTION Orthopol_GetZeros(obj, n) RESULT(ans)
    CLASS(JacobiSpace1D_), INTENT(IN) :: obj
    !! the Jacobi space
    INTEGER(I4B), INTENT(IN) :: n
    !! degree of the polynomial, `n >= 1`
    REAL(DFP) :: ans(n)
    !! the zeros of the polynomial
  END FUNCTION Orthopol_GetZeros
END INTERFACE

!----------------------------------------------------------------------------
!                                                     GetQuadrature@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-17
! summary: Returns the quadrature points and weights of the Jacobi weight
!
! Returns the points and weights of a quadrature rule with `n` points.
! The rule integrates against the weight `(1-x)^alpha (1+x)^beta`
! on `[-1, 1]`.
!
! The first column of the result holds the points. The second column
! holds the weights.
!
! Examples
!
! - [test 1](|classes|Jacobi1D/examples/GetQuadrature_test_1.F90)
!
! See also: [[Orthopol_GetZeros]]

INTERFACE
  MODULE FUNCTION Orthopol_GetQuadrature(obj, n, quadType) RESULT(ans)
    CLASS(JacobiSpace1D_), INTENT(IN) :: obj
    !! the Jacobi space
    INTEGER(I4B), INTENT(IN) :: n
    !! number of points, `n >= 1`; `n >= 2` for `GaussLobatto`
    INTEGER(I4B), INTENT(IN) :: quadType
    !! `Gauss`, `GaussRadau`, `GaussRadauLeft`, `GaussRadauRight` or
    !! `GaussLobatto`
    REAL(DFP) :: ans(n, 2)
    !! `ans(:, 1)` holds the points, `ans(:, 2)` holds the weights
  END FUNCTION Orthopol_GetQuadrature
END INTERFACE

!----------------------------------------------------------------------------
!                                                          EvalAll@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-17
! summary: Evaluates the Jacobi polynomials of degree 0 to n at one point
!
! Evaluates all Jacobi polynomials of degree 0 to `n` at the point `x`.
! Entry `ans(j+1)` holds the value of the polynomial of degree `j`.
!
! Examples
!
! - [test 1](|classes|Jacobi1D/examples/EvalAll_test_1.F90)
!
! See also: [[Orthopol_EvalAll2]], [[Orthopol_Eval1]]

INTERFACE
  MODULE PURE FUNCTION Orthopol_EvalAll1(obj, n, x) RESULT(ans)
    CLASS(JacobiSpace1D_), INTENT(IN) :: obj
    !! the Jacobi space
    INTEGER(I4B), INTENT(IN) :: n
    !! highest degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: x
    !! point of evaluation
    REAL(DFP) :: ans(n + 1)
    !! values of the polynomials of degree 0 to `n` at `x`
  END FUNCTION Orthopol_EvalAll1
END INTERFACE

!----------------------------------------------------------------------------
!                                                          EvalAll@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-17
! summary: Evaluates the Jacobi polynomials of degree 0 to n at many points
!
! Evaluates all Jacobi polynomials of degree 0 to `n` at each point
! of `x`. Entry `ans(i, j+1)` holds the value of the polynomial of
! degree `j` at the point `x(i)`.
!
! @warning
! The implementation of this function is empty at present. It does
! not set `ans`.
! @endwarning
!
! Examples
!
! - [test 1](|classes|Jacobi1D/examples/EvalAll_test_1.F90)
!
! See also: [[Orthopol_EvalAll1]]

INTERFACE
  MODULE PURE FUNCTION Orthopol_EvalAll2(obj, n, x) RESULT(ans)
    CLASS(JacobiSpace1D_), INTENT(IN) :: obj
    !! the Jacobi space
    INTEGER(I4B), INTENT(IN) :: n
    !! highest degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: x(:)
    !! points of evaluation
    REAL(DFP) :: ans(SIZE(x), n + 1)
    !! values of the polynomials of degree 0 to `n` at each point
  END FUNCTION Orthopol_EvalAll2
END INTERFACE

!----------------------------------------------------------------------------
!                                                          Eval@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-17
! summary: Evaluates the Jacobi polynomial of degree n at one point
!
! Returns the value of the Jacobi polynomial of degree `n` at `x`.
!
! Examples
!
! - [test 1](|classes|Jacobi1D/examples/Eval_test_1.F90)
!
! See also: [[Orthopol_Eval2]], [[Orthopol_EvalAll1]]

INTERFACE
  MODULE PURE FUNCTION Orthopol_Eval1(obj, n, x) RESULT(ans)
    CLASS(JacobiSpace1D_), INTENT(IN) :: obj
    !! the Jacobi space
    INTEGER(I4B), INTENT(IN) :: n
    !! degree of the polynomial, `n >= 0`
    REAL(DFP), INTENT(IN) :: x
    !! point of evaluation
    REAL(DFP) :: ans
    !! value of the polynomial at `x`
  END FUNCTION Orthopol_Eval1
END INTERFACE

!----------------------------------------------------------------------------
!                                                          Eval@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-17
! summary: Evaluates the Jacobi polynomial of degree n at many points
!
! Returns the values of the Jacobi polynomial of degree `n` at each
! point of `x`.
!
! Examples
!
! - [test 1](|classes|Jacobi1D/examples/Eval_test_1.F90)
!
! See also: [[Orthopol_Eval1]]

INTERFACE
  MODULE PURE FUNCTION Orthopol_Eval2(obj, n, x) RESULT(ans)
    CLASS(JacobiSpace1D_), INTENT(IN) :: obj
    !! the Jacobi space
    INTEGER(I4B), INTENT(IN) :: n
    !! degree of the polynomial, `n >= 0`
    REAL(DFP), INTENT(IN) :: x(:)
    !! points of evaluation
    REAL(DFP) :: ans(SIZE(x))
    !! values of the polynomial at each point
  END FUNCTION Orthopol_Eval2
END INTERFACE

!----------------------------------------------------------------------------
!                                                          EvalSum@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-17
! summary: Evaluates a Jacobi series at one point
!
! Evaluates the finite sum of Jacobi polynomials of degree 0 to `n`
! at the point `x`. The array `coeff` holds the weights of the sum.
!
! Formula:
!   $$ ans = \sum_{j=0}^{n} coeff_j P_j(x) $$
!
! Examples
!
! - [test 1](|classes|Jacobi1D/examples/EvalSum_test_1.F90)
!
! See also: [[Orthopol_EvalSum2]]

INTERFACE
  MODULE PURE FUNCTION Orthopol_EvalSum1(obj, n, x, coeff) RESULT(ans)
    CLASS(JacobiSpace1D_), INTENT(IN) :: obj
    !! the Jacobi space
    INTEGER(I4B), INTENT(IN) :: n
    !! highest degree of the series, `n >= 0`
    REAL(DFP), INTENT(IN) :: x
    !! point of evaluation
    REAL(DFP), INTENT(IN) :: coeff(0:n)
    !! coefficient of each term, `coeff(j)` for the degree `j`
    REAL(DFP) :: ans
    !! value of the series at `x`
  END FUNCTION Orthopol_EvalSum1
END INTERFACE

!----------------------------------------------------------------------------
!                                                          EvalSum@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-17
! summary: Evaluates a Jacobi series at many points
!
! Evaluates the finite sum of Jacobi polynomials of degree 0 to `n`
! at each point of `x`. The array `coeff` holds the weights of the sum.
!
! Formula:
!   $$ ans_i = \sum_{j=0}^{n} coeff_j P_j(x_i) $$
!
! Examples
!
! - [test 1](|classes|Jacobi1D/examples/EvalSum_test_1.F90)
!
! See also: [[Orthopol_EvalSum1]]

INTERFACE
  MODULE PURE FUNCTION Orthopol_EvalSum2(obj, n, x, coeff) RESULT(ans)
    CLASS(JacobiSpace1D_), INTENT(IN) :: obj
    !! the Jacobi space
    INTEGER(I4B), INTENT(IN) :: n
    !! highest degree of the series, `n >= 0`
    REAL(DFP), INTENT(IN) :: x(:)
    !! points of evaluation
    REAL(DFP), INTENT(IN) :: coeff(0:n)
    !! coefficient of each term, `coeff(j)` for the degree `j`
    REAL(DFP) :: ans(SIZE(x))
    !! value of the series at each point
  END FUNCTION Orthopol_EvalSum2
END INTERFACE

!----------------------------------------------------------------------------
!                                                   GradientEvalAll@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-17
! summary: Evaluates the derivatives of Jacobi polynomials at one point
!
! Evaluates the first derivative of each Jacobi polynomial of degree
! 0 to `n` at the point `x`. Entry `ans(j+1)` belongs to the degree `j`.
!
! Examples
!
! - [test 1](|classes|Jacobi1D/examples/GradientEvalAll_test_1.F90)
!
! See also: [[Orthopol_GradientEvalAll2]], [[Orthopol_EvalAll1]]

INTERFACE
  MODULE PURE FUNCTION Orthopol_GradientEvalAll1(obj, n, x) RESULT(ans)
    CLASS(JacobiSpace1D_), INTENT(IN) :: obj
    !! the Jacobi space
    INTEGER(I4B), INTENT(IN) :: n
    !! highest degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: x
    !! point of evaluation
    REAL(DFP) :: ans(n + 1)
    !! derivatives of the polynomials of degree 0 to `n` at `x`
  END FUNCTION Orthopol_GradientEvalAll1
END INTERFACE

!----------------------------------------------------------------------------
!                                                    GradientEvalAll@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-17
! summary: Evaluates the derivatives of Jacobi polynomials at many points
!
! Evaluates the first derivative of each Jacobi polynomial of degree
! 0 to `n` at each point of `x`. Entry `ans(i, j+1)` holds the derivative
! of the polynomial of degree `j` at the point `x(i)`.
!
! Examples
!
! - [test 1](|classes|Jacobi1D/examples/GradientEvalAll_test_1.F90)
!
! See also: [[Orthopol_GradientEvalAll1]]

INTERFACE
  MODULE PURE FUNCTION Orthopol_GradientEvalAll2(obj, n, x) RESULT(ans)
    CLASS(JacobiSpace1D_), INTENT(IN) :: obj
    !! the Jacobi space
    INTEGER(I4B), INTENT(IN) :: n
    !! highest degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: x(:)
    !! points of evaluation
    REAL(DFP) :: ans(SIZE(x), n + 1)
    !! derivatives of the polynomials of degree 0 to `n` at each point
  END FUNCTION Orthopol_GradientEvalAll2
END INTERFACE

!----------------------------------------------------------------------------
!                                                      GradientEval@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-17
! summary: Evaluates the derivative of a Jacobi polynomial at one point
!
! Returns the first derivative of the Jacobi polynomial of degree `n`
! at `x`.
!
! Examples
!
! - [test 1](|classes|Jacobi1D/examples/GradientEval_test_1.F90)
!
! See also: [[Orthopol_GradientEval2]], [[Orthopol_GradientEvalAll1]]

INTERFACE
  MODULE PURE FUNCTION Orthopol_GradientEval1(obj, n, x) RESULT(ans)
    CLASS(JacobiSpace1D_), INTENT(IN) :: obj
    !! the Jacobi space
    INTEGER(I4B), INTENT(IN) :: n
    !! degree of the polynomial, `n >= 0`
    REAL(DFP), INTENT(IN) :: x
    !! point of evaluation
    REAL(DFP) :: ans
    !! derivative of the polynomial at `x`
  END FUNCTION Orthopol_GradientEval1
END INTERFACE

!----------------------------------------------------------------------------
!                                                       GradientEval@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-17
! summary: Evaluates the derivative of a Jacobi polynomial at many points
!
! Returns the first derivative of the Jacobi polynomial of degree `n`
! at each point of `x`.
!
! Examples
!
! - [test 1](|classes|Jacobi1D/examples/GradientEval_test_1.F90)
!
! See also: [[Orthopol_GradientEval1]]

INTERFACE
  MODULE PURE FUNCTION Orthopol_GradientEval2(obj, n, x) RESULT(ans)
    CLASS(JacobiSpace1D_), INTENT(IN) :: obj
    !! the Jacobi space
    INTEGER(I4B), INTENT(IN) :: n
    !! degree of the polynomial, `n >= 0`
    REAL(DFP), INTENT(IN) :: x(:)
    !! points of evaluation
    REAL(DFP) :: ans(SIZE(x))
    !! derivative of the polynomial at each point
  END FUNCTION Orthopol_GradientEval2
END INTERFACE

!----------------------------------------------------------------------------
!                                                    GradientEvalSum@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-17
! summary: Evaluates the first derivative of a Jacobi series at one point
!
! Evaluates the first derivative of the finite sum of Jacobi polynomials
! of degree 0 to `n` at the point `x`. The array `coeff` holds the
! weights of the sum.
!
! Formula:
!   $$ ans = \sum_{j=0}^{n} coeff_j P_j'(x) $$
!
! Examples
!
! - [test 1](|classes|Jacobi1D/examples/GradientEvalSum_test_1.F90)
!
! See also: [[Orthopol_GradientEvalSum2]], [[Orthopol_GradientEvalSum3]]

INTERFACE
  MODULE PURE FUNCTION Orthopol_GradientEvalSum1(obj, n, x, coeff) RESULT(ans)
    CLASS(JacobiSpace1D_), INTENT(IN) :: obj
    !! the Jacobi space
    INTEGER(I4B), INTENT(IN) :: n
    !! highest degree of the series, `n >= 0`
    REAL(DFP), INTENT(IN) :: x
    !! point of evaluation
    REAL(DFP), INTENT(IN) :: coeff(0:n)
    !! coefficient of each term, `coeff(j)` for the degree `j`
    REAL(DFP) :: ans
    !! first derivative of the series at `x`
  END FUNCTION Orthopol_GradientEvalSum1
END INTERFACE

!----------------------------------------------------------------------------
!                                                    GradientEvalSum@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-17
! summary: Evaluates the first derivative of a Jacobi series at many points
!
! Evaluates the first derivative of the finite sum of Jacobi polynomials
! of degree 0 to `n` at each point of `x`. The array `coeff` holds the
! weights of the sum.
!
! Formula:
!   $$ ans_i = \sum_{j=0}^{n} coeff_j P_j'(x_i) $$
!
! Examples
!
! - [test 1](|classes|Jacobi1D/examples/GradientEvalSum_test_1.F90)
!
! See also: [[Orthopol_GradientEvalSum1]],[[Orthopol_GradientEvalSum4]]

INTERFACE
  MODULE PURE FUNCTION Orthopol_GradientEvalSum2(obj, n, x, coeff) RESULT(ans)
    CLASS(JacobiSpace1D_), INTENT(IN) :: obj
    !! the Jacobi space
    INTEGER(I4B), INTENT(IN) :: n
    !! highest degree of the series, `n >= 0`
    REAL(DFP), INTENT(IN) :: x(:)
    !! points of evaluation
    REAL(DFP), INTENT(IN) :: coeff(0:n)
    !! coefficient of each term, `coeff(j)` for the degree `j`
    REAL(DFP) :: ans(SIZE(x))
    !! first derivative of the series at each point
  END FUNCTION Orthopol_GradientEvalSum2
END INTERFACE

!----------------------------------------------------------------------------
!                                                    GradientEvalSum@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-17
! summary: Evaluates the kth derivative of a Jacobi series at one point
!
! Evaluates the `k`th derivative of the finite sum of Jacobi polynomials
! of degree 0 to `n` at the point `x`. The array `coeff` holds the
! weights of the sum.
!
! If `k = 0`, the result is the value of the series. If `k > n` or
! `k < 0`, the result is zero.
!
! Formula:
!   $$ ans = \sum_{j=0}^{n} coeff_j P_j^{(k)}(x) $$
!
! Examples
!
! - [test 1](|classes|Jacobi1D/examples/GradientEvalSum_test_1.F90)
!
! See also: [[Orthopol_GradientEvalSum1]], [[Orthopol_GradientEvalSum4]]

INTERFACE
  MODULE PURE FUNCTION Orthopol_GradientEvalSum3(obj, n, x, coeff, k) &
    & RESULT(ans)
    CLASS(JacobiSpace1D_), INTENT(IN) :: obj
    !! the Jacobi space
    INTEGER(I4B), INTENT(IN) :: n
    !! highest degree of the series, `n >= 0`
    REAL(DFP), INTENT(IN) :: x
    !! point of evaluation
    REAL(DFP), INTENT(IN) :: coeff(0:n)
    !! coefficient of each term, `coeff(j)` for the degree `j`
    INTEGER(I4B), INTENT(IN) :: k
    !! order of the derivative
    REAL(DFP) :: ans
    !! `k`th derivative of the series at `x`
  END FUNCTION Orthopol_GradientEvalSum3
END INTERFACE

!----------------------------------------------------------------------------
!                                                    GradientEvalSum@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-17
! summary: Evaluates the kth derivative of a Jacobi series at many points
!
! Evaluates the `k`th derivative of the finite sum of Jacobi polynomials
! of degree 0 to `n` at each point of `x`. The array `coeff` holds the
! weights of the sum.
!
! If `k = 0`, the result is the value of the series. If `k > n` or
! `k < 0`, the result is zero.
!
! Formula:
!   $$ ans_i = \sum_{j=0}^{n} coeff_j P_j^{(k)}(x_i) $$
!
! Examples
!
! - [test 1](|classes|Jacobi1D/examples/GradientEvalSum_test_1.F90)
!
! See also: [[Orthopol_GradientEvalSum2]], [[Orthopol_GradientEvalSum3]]

INTERFACE
  MODULE PURE FUNCTION Orthopol_GradientEvalSum4(obj, n, x, coeff, k) &
    & RESULT(ans)
    CLASS(JacobiSpace1D_), INTENT(IN) :: obj
    !! the Jacobi space
    INTEGER(I4B), INTENT(IN) :: n
    !! highest degree of the series, `n >= 0`
    REAL(DFP), INTENT(IN) :: x(:)
    !! points of evaluation
    REAL(DFP), INTENT(IN) :: coeff(0:n)
    !! coefficient of each term, `coeff(j)` for the degree `j`
    INTEGER(I4B), INTENT(IN) :: k
    !! order of the derivative
    REAL(DFP) :: ans(SIZE(x))
    !! `k`th derivative of the series at each point
  END FUNCTION Orthopol_GradientEvalSum4
END INTERFACE

!----------------------------------------------------------------------------
!                                                          Transform@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-13
! summary: Computes the Jacobi coefficients from values at quadrature points
!
! Returns the modal coefficients of a function. The array `coeff` holds
! the function values at the `n+1` quadrature points `x`. The array `w`
! holds the weights of these points.
!
! @note
! `x`, `w` and `quadType` must describe the same quadrature rule. The
! function does not check this.
! @endnote
!
! Examples
!
! - [test 1](|classes|Jacobi1D/examples/Transform_test_1.F90)
!
! See also: [[Orthopol_Transform2]], [[Orthopol_InvTransform1]]

INTERFACE
  MODULE PURE FUNCTION Orthopol_Transform1(obj, n, coeff, x, w, quadType) &
    & RESULT(ans)
    CLASS(JacobiSpace1D_), INTENT(IN) :: obj
    !! the Jacobi space
    INTEGER(I4B), INTENT(IN) :: n
    !! highest degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: coeff(0:n)
    !! values of the function at the quadrature points `x`
    REAL(DFP), INTENT(IN) :: x(0:n)
    !! quadrature points
    REAL(DFP), INTENT(IN) :: w(0:n)
    !! quadrature weights
    INTEGER(I4B), INTENT(IN) :: quadType
    !! quadrature type: `Gauss`, `GaussLobatto`, `GaussRadau`,
    !! `GaussRadauLeft` or `GaussRadauRight`
    REAL(DFP) :: ans(0:n)
    !! modal coefficients, `ans(j)` belongs to the degree `j`
  END FUNCTION Orthopol_Transform1
END INTERFACE

!----------------------------------------------------------------------------
!                                                         Transform@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-13
! summary: Computes the Jacobi coefficients of a function on an interval
!
! Returns the modal coefficients of the function `f` on the interval
! `[x1, x2]`.
!
! 1. It builds `n+1` quadrature points of type `quadType` on `[-1, 1]`.
! 2. It maps the points linearly to `[x1, x2]` and calls `f` there.
! 3. It computes the coefficients from these values.
!
! The polynomials live on `[-1, 1]`. The coefficients therefore describe
! `f` after the map of `[x1, x2]` onto `[-1, 1]`.
!
! @note
! `f` must point to a function before the call.
! @endnote
!
! Examples
!
! - [test 1](|classes|Jacobi1D/examples/Transform_test_1.F90)
!
! See also: [[Orthopol_Transform1]]

INTERFACE
  MODULE FUNCTION Orthopol_Transform2(obj, n, f, quadType, x1, x2) &
    RESULT(ans)
    CLASS(JacobiSpace1D_), INTENT(IN) :: obj
    !! the Jacobi space
    INTEGER(I4B), INTENT(IN) :: n
    !! highest degree, `n >= 0`
    PROCEDURE(iface_1DFunction), POINTER, INTENT(IN) :: f
    !! function of one real variable, defined on `[x1, x2]`
    INTEGER(I4B), INTENT(IN) :: quadType
    !! quadrature type: `Gauss`, `GaussLobatto`, `GaussRadau`,
    !! `GaussRadauLeft` or `GaussRadauRight`
    REAL(DFP), INTENT(IN) :: x1, x2
    !! left end `x1` and right end `x2` of the interval of `f`
    REAL(DFP) :: ans(0:n)
    !! modal coefficients, `ans(j)` belongs to the degree `j`
  END FUNCTION Orthopol_Transform2
END INTERFACE

!----------------------------------------------------------------------------
!                                                      InvTransform@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-13
! summary: Evaluates a Jacobi expansion from its coefficients at one point
!
! Returns the value at `x` of the expansion with the modal coefficients
! `coeff`. This undoes [[Orthopol_Transform1]].
!
! Formula:
!   $$ ans = \sum_{j=0}^{n} coeff_j P_j(x) $$
!
! Examples
!
! - [test 1](|classes|Jacobi1D/examples/InvTransform_test_1.F90)
!
! See also: [[Orthopol_InvTransform2]], [[Orthopol_Transform1]]

INTERFACE
  MODULE PURE FUNCTION Orthopol_InvTransform1(obj, n, coeff, x) &
    & RESULT(ans)
    CLASS(JacobiSpace1D_), INTENT(IN) :: obj
    !! the Jacobi space
    INTEGER(I4B), INTENT(IN) :: n
    !! highest degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: coeff(0:n)
    !! modal coefficients, `coeff(j)` for the degree `j`
    REAL(DFP), INTENT(IN) :: x
    !! point of evaluation
    REAL(DFP) :: ans
    !! value of the expansion at `x`
  END FUNCTION Orthopol_InvTransform1
END INTERFACE

!----------------------------------------------------------------------------
!                                                      InvTransform@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-13
! summary: Evaluates a Jacobi expansion from its coefficients at many points
!
! Returns the values at the points `x` of the expansion with the modal
! coefficients `coeff`. Entry `ans(i)` is the value at `x(i)`.
!
! Formula:
!   $$ ans_i = \sum_{j=0}^{n} coeff_j P_j(x_i) $$
!
! Examples
!
! - [test 1](|classes|Jacobi1D/examples/InvTransform_test_1.F90)
!
! See also: [[Orthopol_InvTransform1]]

INTERFACE
  MODULE PURE FUNCTION Orthopol_InvTransform2(obj, n, coeff, x) &
    & RESULT(ans)
    CLASS(JacobiSpace1D_), INTENT(IN) :: obj
    !! the Jacobi space
    INTEGER(I4B), INTENT(IN) :: n
    !! highest degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: coeff(0:n)
    !! modal coefficients, `coeff(j)` for the degree `j`
    REAL(DFP), INTENT(IN) :: x(:)
    !! points of evaluation
    REAL(DFP) :: ans(SIZE(x))
    !! values of the expansion at the points `x`
  END FUNCTION Orthopol_InvTransform2
END INTERFACE

!----------------------------------------------------------------------------
!                                                      GradientCoeff@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-13
! summary: Returns the modal coefficients of the derivative of an expansion
!
! Takes the modal coefficients of a Jacobi expansion. Returns the modal
! coefficients of its first derivative in the same basis.
! The derivative has degree `n - 1`, so `ans(n)` is zero.
!
! Formula:
!   $$ \sum_{j=0}^{n} ans_j P_j(x) = \sum_{j=0}^{n} coeff_j P_j'(x) $$
!
! See also: [[Orthopol_Transform1]], [[Orthopol_InvTransform1]]

INTERFACE
  MODULE PURE FUNCTION Orthopol_GradientCoeff(obj, n, coeff) RESULT(ans)
    CLASS(JacobiSpace1D_), INTENT(IN) :: obj
    !! the Jacobi space
    INTEGER(I4B), INTENT(IN) :: n
    !! highest degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: coeff(0:n)
    !! modal coefficients, for example from `Transform`
    REAL(DFP) :: ans(0:n)
    !! modal coefficients of the derivative, with `ans(n) = 0`
  END FUNCTION Orthopol_GradientCoeff
END INTERFACE

!----------------------------------------------------------------------------
!                                                            DMatrix@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-13
! summary: Returns the nodal first derivative matrix
!
! Returns the matrix that differentiates a nodal polynomial.
! Multiply it by the values of a polynomial at the `n + 1` nodes `x`.
! The product is the first derivative at the same nodes.
!
! The nodes must be the points of a Jacobi quadrature rule of this
! space. The rule is `Gauss` or `GaussLobatto`, and `quadType` must name
! it. For any other `quadType`, the result is a zero matrix.
!
! Formula:
!   $$ f'(x_i) = \sum_{j=0}^{n} D_{ij} f(x_j) $$
!
! See also: [[Orthopol_GradientCoeff]]

INTERFACE
  MODULE PURE FUNCTION Orthopol_DMatrix(obj, n, x, quadType) RESULT(ans)
    CLASS(JacobiSpace1D_), INTENT(IN) :: obj
    !! the Jacobi space
    INTEGER(I4B), INTENT(IN) :: n
      !! interpolation degree, `n >= 0`; there are `n + 1` nodes
    REAL(DFP), INTENT(IN) :: x(0:n)
      !! quadrature nodes
    INTEGER(I4B), INTENT(IN) :: quadType
      !! quadrature type, `Gauss` or `GaussLobatto`
    REAL(DFP) :: ans(0:n, 0:n)
      !! differentiation matrix `D`, indexed from 0 in both directions
  END FUNCTION Orthopol_DMatrix
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE JacobiSpace1D_Class
