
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

!> author: Vikas Sharma, Ph. D.
! date: 5 Aug 2022
! summary: Space of orthogonal polynomial is defined

MODULE AbstractOrthopolSpace1D_Class
USE BaseType, ONLY: iface_1DFunction
USE String_Class, ONLY: String
USE GlobalData
USE AbstractBasis_Class
IMPLICIT NONE
PRIVATE

!----------------------------------------------------------------------------
!                                                   AbstractOrthopolSpace1D_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-17
! summary: Abstract datatype for space of orthogonal functions
!
! This type is the base of spaces spanned by 1D orthogonal polynomials.
! It stores the domain of the polynomials.
! The default domain is `[-1, 1]`.
!
! A child type adds the polynomial family.
! It must implement the deferred methods: the recurrence and leading
! coefficients, the norms, the zeros and the quadrature rules.
! This type provides the methods for evaluation, transform and
! differentiation.
! They need only `GetRecurrenceCoeff2` and `GetQuadrature`.
! A child can override them with faster versions.
!
! The domain is private.
! Use `SetParam` to change it and `Display` to print it.
!
! Changes:
!   - 2026-12-15: The methods of the polynomial family are deferred
!   - 2026-12-15: The methods for evaluation, transform and
!     differentiation work, they were empty before
!   - 2026-12-15: `GradientCoeff` and `DMatrix` are public
!
! Examples
!
! - [test 1](|classes|AbstractOrthopol1D/examples/SetParam_test_1.F90)
!   sets, resets and displays the domain
! - [test 2](|classes|AbstractOrthopol1D/examples/OrthopolSpace1D_test_1.F90)
!   defines a child type and uses the methods of this type
!
! See also: [[AbstractOrthopolSpace1DPointer_]]

TYPE, ABSTRACT :: AbstractOrthopolSpace1D_
  PRIVATE
  REAL(DFP) :: domain(2) = [-1.0_DFP, 1.0_DFP]
    !! end points of the domain of the polynomials, default `[-1, 1]`
CONTAINS
  !!
  PRIVATE
  !!
  !! @ConstructorMethods
  !!
  PROCEDURE, PUBLIC, PASS(obj) :: DEALLOCATE => Orthopol_Deallocate
  !! resets the domain to `[-1, 1]`
  PROCEDURE, PUBLIC, PASS(obj) :: SetParam => Orthopol_SetParam
  !! sets the domain
  PROCEDURE, PUBLIC, PASS(obj) :: Display => Orthopol_Display
  !! displays the domain
  !!
  !!
  !!
  PROCEDURE(Orthopol_GetRecurrenceCoeff), DEFERRED, PUBLIC, PASS(obj) :: &
    & GetRecurrenceCoeff
  !! returns the recurrence coefficients for monic polynomials
  PROCEDURE(Orthopol_GetRecurrenceCoeff2), DEFERRED, PUBLIC, PASS(obj) :: &
    & GetRecurrenceCoeff2
  !! returns the recurrence coefficients for general case
  !! $P_{n+1}=(a_{n}x+b_{n}) P_{n}-c_{n}P_{n-1}$
  PROCEDURE(Orthopol_GetAlpha), DEFERRED, PUBLIC, PASS(obj) :: GetAlpha
  !! Returns $\alpha_{n}$ for monic case
  PROCEDURE(Orthopol_GetBeta), DEFERRED, PUBLIC, PASS(obj) :: GetBeta
  !! Returns $\beta_{n}$ for monic case
  PROCEDURE(Orthopol_GetLeadingCoeff), DEFERRED, PUBLIC, PASS(obj) :: &
    & GetLeadingCoeff
  !! Returns the leading coefficient
  PROCEDURE(Orthopol_GetLeadingCoeffRatio), DEFERRED, PUBLIC, PASS(obj) :: &
    & GetLeadingCoeffRatio
  !! Ratio of leading coefficient (n+1)/n
  PROCEDURE(Orthopol_GetNormSqr), DEFERRED, PUBLIC, PASS(obj) :: GetNormSqr
  !! Returns the square of norm
  PROCEDURE(Orthopol_GetNormSqr2), DEFERRED, PUBLIC, PASS(obj) :: &
    & GetNormSqr2
  !! Returns the square of norm from order 0 to n
  PROCEDURE(Orthopol_GetNormSqrRatio), DEFERRED, PUBLIC, PASS(obj) :: &
    & GetNormSqrRatio
  !! Returns the ratio of square of norm
  PROCEDURE(Orthopol_GetZeros), DEFERRED, PUBLIC, PASS(obj) :: GetZeros
  !! Zeros of the orthogonal polynomial
  PROCEDURE(Orthopol_GetQuadrature), DEFERRED, PUBLIC, PASS(obj) :: &
    & GetQuadrature
  !! Quadrature points
  PROCEDURE, PRIVATE, PASS(obj) :: EvalAll1 => &
    & Orthopol_EvalAll1
  !! Evaluate polynomials of from order 0 to N at single point
  PROCEDURE, PRIVATE, PASS(obj) :: EvalAll2 => &
    & Orthopol_EvalAll2
  !! Evaluate polynomials of from order 0 to N at several point
  GENERIC, PUBLIC :: EvalAll => EvalAll1, EvalAll2
  !!
  PROCEDURE, PRIVATE, PASS(obj) :: Eval1 => &
    & Orthopol_Eval1
  !! Evaluate polynomials of order n<N at single point
  PROCEDURE, PRIVATE, PASS(obj) :: Eval2 => &
    & Orthopol_Eval2
  !! Evaluate polynomials of order n<N at several points
  GENERIC, PUBLIC :: Eval => Eval1, Eval2
  !!
  PROCEDURE, PRIVATE, PASS(obj) :: EvalSum1 => Orthopol_EvalSum1
  !! Evaluate the series or orthogonal expansion
  PROCEDURE, PRIVATE, PASS(obj) :: EvalSum2 => Orthopol_EvalSum2
  !! Evaluate the series or orthogonal expansion
  GENERIC, PUBLIC :: EvalSum => EvalSum1, EvalSum2
  !!
  PROCEDURE, PRIVATE, PASS(obj) :: GradientEvalAll1 => &
    & Orthopol_GradientEvalAll1
  !! Evaluate Gradient of orthopol order n<N at a single point
  PROCEDURE, PRIVATE, PASS(obj) :: GradientEvalAll2 => &
    & Orthopol_GradientEvalAll2
  !! Evaluate Gradient of orthopol order n<N at several points
  GENERIC, PUBLIC :: GradientEvalAll => GradientEvalAll1, GradientEvalAll2
  !!
  PROCEDURE, PRIVATE, PASS(obj) :: GradientEval1 => &
    & Orthopol_GradientEval1
  !! Evaluate Gradient of orthopol order n<N at a single point
  PROCEDURE, PRIVATE, PASS(obj) :: GradientEval2 => &
    & Orthopol_GradientEval2
  !! Evaluate Gradient of orthopol order n<N at several points
  GENERIC, PUBLIC :: GradientEval => GradientEval1, GradientEval2
  !! Generic method to evaluate gradient of orthopol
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
  GENERIC, PUBLIC :: GradientEvalSum => &
    & GradientEvalSum1, GradientEvalSum2, &
    & GradientEvalSum3, GradientEvalSum4
  !!
  PROCEDURE, PRIVATE, PASS(obj) :: Transform1 => Orthopol_Transform1
  !! Orthogonal transform
  PROCEDURE, PRIVATE, PASS(obj) :: Transform2 => Orthopol_Transform2
  !! Orthogonal transform
  GENERIC, PUBLIC :: Transform => Transform1, Transform2
  !!
  PROCEDURE, PRIVATE, PASS(obj) :: InvTransform1 => Orthopol_InvTransform1
  !! Inverse orthogonal transform
  PROCEDURE, PRIVATE, PASS(obj) :: InvTransform2 => Orthopol_InvTransform2
  !! Inverse orthogonal transform
  GENERIC, PUBLIC :: InvTransform => InvTransform1, InvTransform2
  !!
  PROCEDURE, PUBLIC, PASS(obj) :: GradientCoeff => Orthopol_GradientCoeff
  !! Coefficient of Gradient
  PROCEDURE, PUBLIC, PASS(obj) :: DMatrix => Orthopol_DMatrix
  !! Differentiation matrix
END TYPE AbstractOrthopolSpace1D_

PUBLIC :: AbstractOrthopolSpace1D_

!----------------------------------------------------------------------------
!                                           AbstractOrthopolSpace1DPointer_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Pointer wrapper for [[AbstractOrthopolSpace1D_]]
!
! This type holds a pointer to an [[AbstractOrthopolSpace1D_]] object.
! Use it to build arrays of pointers to spaces of different child types.
! The pointer is null by default.

TYPE :: AbstractOrthopolSpace1DPointer_
  CLASS(AbstractOrthopolSpace1D_), POINTER :: ptr => NULL()
  !! pointer to the space
END TYPE AbstractOrthopolSpace1DPointer_

PUBLIC :: AbstractOrthopolSpace1DPointer_

!----------------------------------------------------------------------------
!                                                        Deallocate@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-04
! summary: Reset the space to its default state
!
! This subroutine sets the domain of `obj` back to `[-1, 1]`.
! It is also available as the generic function
! `AbstractOrthopolSpace1DDeallocate`.
!
! Examples
!
! - [test 1](|classes|AbstractOrthopol1D/examples/SetParam_test_1.F90)

INTERFACE
  MODULE SUBROUTINE Orthopol_Deallocate(obj)
    CLASS(AbstractOrthopolSpace1D_), INTENT(INOUT) :: obj
    !! orthogonal polynomial space
  END SUBROUTINE Orthopol_Deallocate
END INTERFACE

INTERFACE AbstractOrthopolSpace1DDeallocate
  MODULE PROCEDURE Orthopol_Deallocate
END INTERFACE AbstractOrthopolSpace1DDeallocate

PUBLIC :: AbstractOrthopolSpace1DDeallocate

!----------------------------------------------------------------------------
!                                                            SetParam@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-17
! summary: Set the parameters of the space
!
! This subroutine sets the domain of `obj` when `domain` is present.
! Without `domain`, it changes nothing.
!
! Examples
!
! - [test 1](|classes|AbstractOrthopol1D/examples/SetParam_test_1.F90)

INTERFACE
  MODULE PURE SUBROUTINE Orthopol_SetParam(obj, domain)
    CLASS(AbstractOrthopolSpace1D_), INTENT(INOUT) :: obj
    !! orthogonal polynomial space
    REAL(DFP), OPTIONAL, INTENT(IN) :: domain(2)
    !! end points of the domain, `domain(1)` is the left end
  END SUBROUTINE Orthopol_SetParam
END INTERFACE

!----------------------------------------------------------------------------
!                                                            Display@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-17
! summary: Display the contents of the space
!
! This subroutine writes the message `msg` on the first line.
! Then it writes the domain of `obj` with the label `domain=`.
! It is also available as the generic subroutine
! `AbstractOrthopolSpace1DDisplay`.
!
! Changes:
!   - 2026-12-15: Writes `msg`, it was ignored before
!   - 2026-12-15: `obj` has `INTENT(IN)`
!
! Examples
!
! - [test 1](|classes|AbstractOrthopol1D/examples/SetParam_test_1.F90)
! - [test 2](|classes|AbstractOrthopol1D/examples/Display_test_2.F90)
!   with a message

INTERFACE
  MODULE SUBROUTINE Orthopol_Display(obj, msg, unitno)
    CLASS(AbstractOrthopolSpace1D_), INTENT(IN) :: obj
    !! orthogonal polynomial space
    CHARACTER(LEN=*), INTENT(IN) :: msg
    !! message written before the domain
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitno
    !! unit number of the output, default is the screen
  END SUBROUTINE Orthopol_Display
END INTERFACE

INTERFACE AbstractOrthopolSpace1DDisplay
  MODULE PROCEDURE Orthopol_Display
END INTERFACE AbstractOrthopolSpace1DDisplay

PUBLIC :: AbstractOrthopolSpace1DDisplay

!----------------------------------------------------------------------------
!                                                 GetRecurrenceCoeff@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-17
! summary: Returns the recurrence coefficients of monic polynomials
!
! This function returns the coefficients `alpha` and `beta` of the
! three-term recurrence of monic polynomials, for orders 0 to `n-1`.
!
! The method is deferred. Each child type implements it.
!
! See also: [[Orthopol_GetRecurrenceCoeff2]]

ABSTRACT INTERFACE
  PURE FUNCTION Orthopol_GetRecurrenceCoeff(obj, n) RESULT(ans)
    IMPORT AbstractOrthopolSpace1D_, DFP, I4B
    CLASS(AbstractOrthopolSpace1D_), INTENT(IN) :: obj
    !! orthogonal polynomial space
    INTEGER(I4B), INTENT(IN) :: n
    !! number of orders, rows are for orders 0 to `n-1`
    REAL(DFP) :: ans(0:n - 1, 1:2)
    !! `ans(:, 1)` holds alpha and `ans(:, 2)` holds beta
  END FUNCTION Orthopol_GetRecurrenceCoeff
END INTERFACE

!----------------------------------------------------------------------------
!                                                GetRecurrenceCoeff2@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-17
! summary: Returns the recurrence coefficients of standard polynomials
!
! This function returns the coefficients `a`, `b` and `c` of the
! three-term recurrence of standard polynomials, for orders 0 to `n-1`.
!
! The method is deferred. Each child type implements it.
! The evaluation methods of this type start from $P_0 = 1$ and use these
! coefficients. They do not use $c_0$.
!
! Formula:
!   $$ P_{k+1}(x) = (a_k x + b_k) P_k(x) - c_k P_{k-1}(x) $$
!
! See also: [[Orthopol_GetRecurrenceCoeff]]

ABSTRACT INTERFACE
  PURE FUNCTION Orthopol_GetRecurrenceCoeff2(obj, n) RESULT(ans)
    IMPORT AbstractOrthopolSpace1D_, DFP, I4B
    CLASS(AbstractOrthopolSpace1D_), INTENT(IN) :: obj
    !! orthogonal polynomial space
    INTEGER(I4B), INTENT(IN) :: n
    !! number of orders, rows are for orders 0 to `n-1`
    REAL(DFP) :: ans(0:n - 1, 1:3)
    !! `ans(:, 1)` holds a, `ans(:, 2)` holds b and `ans(:, 3)` holds c
  END FUNCTION Orthopol_GetRecurrenceCoeff2
END INTERFACE

!----------------------------------------------------------------------------
!                                                           GetAlpha@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-17
! summary: Returns the recurrence coefficient alpha of monic polynomials
!
! This function returns the coefficient `alpha` of the three-term
! recurrence of monic polynomials for order `n`.
!
! The method is deferred. Each child type implements it.
!
! See also: [[Orthopol_GetBeta]], [[Orthopol_GetRecurrenceCoeff]]

ABSTRACT INTERFACE
  PURE FUNCTION Orthopol_GetAlpha(obj, n) RESULT(ans)
    IMPORT AbstractOrthopolSpace1D_, DFP, I4B
    CLASS(AbstractOrthopolSpace1D_), INTENT(IN) :: obj
    !! orthogonal polynomial space
    INTEGER(I4B), INTENT(IN) :: n
    !! order of the polynomial
    REAL(DFP) :: ans
    !! coefficient `alpha`
  END FUNCTION Orthopol_GetAlpha
END INTERFACE

!----------------------------------------------------------------------------
!                                                           GetBeta@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-17
! summary: Returns the recurrence coefficient beta of monic polynomials
!
! This function returns the coefficient `beta` of the three-term
! recurrence of monic polynomials for order `n`.
!
! The method is deferred. Each child type implements it.
!
! See also: [[Orthopol_GetAlpha]], [[Orthopol_GetRecurrenceCoeff]]

ABSTRACT INTERFACE
  PURE FUNCTION Orthopol_GetBeta(obj, n) RESULT(ans)
    IMPORT AbstractOrthopolSpace1D_, DFP, I4B
    CLASS(AbstractOrthopolSpace1D_), INTENT(IN) :: obj
    !! orthogonal polynomial space
    INTEGER(I4B), INTENT(IN) :: n
    !! order of the polynomial
    REAL(DFP) :: ans
    !! coefficient `beta`
  END FUNCTION Orthopol_GetBeta
END INTERFACE

!----------------------------------------------------------------------------
!                                                   GetLeadingCoeff@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-17
! summary: Returns the leading coefficient of the polynomial of order n
!
! This function returns the coefficient of the highest power of `x` in
! the orthogonal polynomial of order `n`.
!
! The method is deferred. Each child type implements it.
!
! See also: [[Orthopol_GetLeadingCoeffRatio]]

ABSTRACT INTERFACE
  PURE FUNCTION Orthopol_GetLeadingCoeff(obj, n) RESULT(ans)
    IMPORT AbstractOrthopolSpace1D_, DFP, I4B
    CLASS(AbstractOrthopolSpace1D_), INTENT(IN) :: obj
    !! orthogonal polynomial space
    INTEGER(I4B), INTENT(IN) :: n
    !! order of the polynomial
    REAL(DFP) :: ans
    !! leading coefficient
  END FUNCTION Orthopol_GetLeadingCoeff
END INTERFACE

!----------------------------------------------------------------------------
!                                               GetLeadingCoeffRatio@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-17
! summary: Returns the ratio of leading coefficients of orders n+1 and n
!
! This function returns the leading coefficient of the polynomial of
! order `n+1` divided by that of order `n`.
!
! The method is deferred. Each child type implements it.
!
! See also: [[Orthopol_GetLeadingCoeff]]

ABSTRACT INTERFACE
  PURE FUNCTION Orthopol_GetLeadingCoeffRatio(obj, n) RESULT(ans)
    IMPORT AbstractOrthopolSpace1D_, DFP, I4B
    CLASS(AbstractOrthopolSpace1D_), INTENT(IN) :: obj
    !! orthogonal polynomial space
    INTEGER(I4B), INTENT(IN) :: n
    !! order of the denominator polynomial
    REAL(DFP) :: ans
    !! ratio of the leading coefficients
  END FUNCTION Orthopol_GetLeadingCoeffRatio
END INTERFACE

!----------------------------------------------------------------------------
!                                                        GetNormSqr@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-17
! summary: Returns the squared norm of the polynomial of order n
!
! This function returns the squared norm of the orthogonal polynomial
! of order `n`.
!
! The method is deferred. Each child type implements it.
!
! See also: [[Orthopol_GetNormSqr2]], [[Orthopol_GetNormSqrRatio]]

ABSTRACT INTERFACE
  PURE FUNCTION Orthopol_GetNormSqr(obj, n) RESULT(ans)
    IMPORT AbstractOrthopolSpace1D_, DFP, I4B
    CLASS(AbstractOrthopolSpace1D_), INTENT(IN) :: obj
    !! orthogonal polynomial space
    INTEGER(I4B), INTENT(IN) :: n
    !! order of the polynomial
    REAL(DFP) :: ans
    !! squared norm
  END FUNCTION Orthopol_GetNormSqr
END INTERFACE

!----------------------------------------------------------------------------
!                                                        GetNormSqr2@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-17
! summary: Returns the squared norms of the polynomials of orders 0 to n
!
! This function returns the squared norms of the orthogonal
! polynomials of orders 0 to `n`.
!
! The method is deferred. Each child type implements it.
!
! See also: [[Orthopol_GetNormSqr]]

ABSTRACT INTERFACE
  PURE FUNCTION Orthopol_GetNormSqr2(obj, n) RESULT(ans)
    IMPORT AbstractOrthopolSpace1D_, DFP, I4B
    CLASS(AbstractOrthopolSpace1D_), INTENT(IN) :: obj
    !! orthogonal polynomial space
    INTEGER(I4B), INTENT(IN) :: n
    !! highest order
    REAL(DFP) :: ans(0:n)
    !! squared norms, `ans(k)` is for order `k`
  END FUNCTION Orthopol_GetNormSqr2
END INTERFACE

!----------------------------------------------------------------------------
!                                                   GetNormSqrRatio@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-17
! summary: Returns the ratio of squared norms of orders n+1 and n
!
! This function returns the squared norm of the polynomial of order
! `n+1` divided by that of order `n`.
!
! The method is deferred. Each child type implements it.
!
! See also: [[Orthopol_GetNormSqr]]

ABSTRACT INTERFACE
  PURE FUNCTION Orthopol_GetNormSqrRatio(obj, n) RESULT(ans)
    IMPORT AbstractOrthopolSpace1D_, DFP, I4B
    CLASS(AbstractOrthopolSpace1D_), INTENT(IN) :: obj
    !! orthogonal polynomial space
    INTEGER(I4B), INTENT(IN) :: n
    !! order of the denominator polynomial
    REAL(DFP) :: ans
    !! ratio of the squared norms
  END FUNCTION Orthopol_GetNormSqrRatio
END INTERFACE

!----------------------------------------------------------------------------
!                                                          GetZeros@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-17
! summary: Returns the zeros of the orthogonal polynomial
!
! This function returns `n` zeros of the orthogonal polynomial.
!
! The method is deferred. Each child type implements it.

ABSTRACT INTERFACE
  FUNCTION Orthopol_GetZeros(obj, n) RESULT(ans)
    IMPORT AbstractOrthopolSpace1D_, DFP, I4B
    CLASS(AbstractOrthopolSpace1D_), INTENT(IN) :: obj
    !! orthogonal polynomial space
    INTEGER(I4B), INTENT(IN) :: n
    !! number of zeros
    REAL(DFP) :: ans(n)
    !! the zeros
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
!
! The method is deferred. Each child type implements it.

ABSTRACT INTERFACE
  FUNCTION Orthopol_GetQuadrature(obj, n, quadType) RESULT(ans)
    IMPORT AbstractOrthopolSpace1D_, DFP, I4B
    CLASS(AbstractOrthopolSpace1D_), INTENT(IN) :: obj
    !! orthogonal polynomial space
    INTEGER(I4B), INTENT(IN) :: n
    !! number of points
    INTEGER(I4B), INTENT(IN) :: quadType
    !! type of rule: Gauss, GaussRadauLeft, GaussRadauRight or
    !! GaussLobatto
    REAL(DFP) :: ans(n, 2)
    !! `ans(:, 1)` holds the points, `ans(:, 2)` holds the weights
  END FUNCTION Orthopol_GetQuadrature
END INTERFACE

!----------------------------------------------------------------------------
!                                                          EvalAll@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-17
! summary: Evaluates the polynomials of orders 0 to n at one point
!
! This function evaluates the orthogonal polynomials of orders 0 to `n`
! at the point `x`.
!
! It uses the recurrence of [[Orthopol_GetRecurrenceCoeff2]].
!
! Examples
!
! - [test 1](|classes|AbstractOrthopol1D/examples/OrthopolSpace1D_test_1.F90)

INTERFACE
  MODULE PURE FUNCTION Orthopol_EvalAll1(obj, n, x) RESULT(ans)
    CLASS(AbstractOrthopolSpace1D_), INTENT(IN) :: obj
    !! orthogonal polynomial space
    INTEGER(I4B), INTENT(IN) :: n
    !! highest order of the polynomials
    REAL(DFP), INTENT(IN) :: x
    !! point of evaluation
    REAL(DFP) :: ans(n + 1)
    !! values, `ans(k + 1)` is for the polynomial of order `k`
  END FUNCTION Orthopol_EvalAll1
END INTERFACE

!----------------------------------------------------------------------------
!                                                          EvalAll@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-17
! summary: Evaluates the polynomials of orders 0 to n at several points
!
! This function evaluates the orthogonal polynomials of orders 0 to `n`
! at every point in `x`.
!
! It uses the recurrence of [[Orthopol_GetRecurrenceCoeff2]].
!
! Examples
!
! - [test 1](|classes|AbstractOrthopol1D/examples/OrthopolSpace1D_test_1.F90)

INTERFACE
  MODULE PURE FUNCTION Orthopol_EvalAll2(obj, n, x) RESULT(ans)
    CLASS(AbstractOrthopolSpace1D_), INTENT(IN) :: obj
    !! orthogonal polynomial space
    INTEGER(I4B), INTENT(IN) :: n
    !! highest order of the polynomials
    REAL(DFP), INTENT(IN) :: x(:)
    !! points of evaluation
    REAL(DFP) :: ans(SIZE(x), n + 1)
    !! values, `ans(i, k + 1)` is the polynomial of order `k` at `x(i)`
  END FUNCTION Orthopol_EvalAll2
END INTERFACE

!----------------------------------------------------------------------------
!                                                          Eval@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-17
! summary: Evaluates the polynomial of order n at one point
!
! This function evaluates the orthogonal polynomial of order `n`
! at the point `x`.
!
! It uses the recurrence of [[Orthopol_GetRecurrenceCoeff2]].
!
! Examples
!
! - [test 1](|classes|AbstractOrthopol1D/examples/OrthopolSpace1D_test_1.F90)

INTERFACE
  MODULE PURE FUNCTION Orthopol_Eval1(obj, n, x) RESULT(ans)
    CLASS(AbstractOrthopolSpace1D_), INTENT(IN) :: obj
    !! orthogonal polynomial space
    INTEGER(I4B), INTENT(IN) :: n
    !! order of the polynomial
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
! summary: Evaluates the polynomial of order n at several points
!
! This function evaluates the orthogonal polynomial of order `n`
! at every point in `x`.
!
! It uses the recurrence of [[Orthopol_GetRecurrenceCoeff2]].
!
! Examples
!
! - [test 1](|classes|AbstractOrthopol1D/examples/OrthopolSpace1D_test_1.F90)

INTERFACE
  MODULE PURE FUNCTION Orthopol_Eval2(obj, n, x) RESULT(ans)
    CLASS(AbstractOrthopolSpace1D_), INTENT(IN) :: obj
    !! orthogonal polynomial space
    INTEGER(I4B), INTENT(IN) :: n
    !! order of the polynomial
    REAL(DFP), INTENT(IN) :: x(:)
    !! points of evaluation
    REAL(DFP) :: ans(SIZE(x))
    !! values, `ans(i)` is the polynomial at `x(i)`
  END FUNCTION Orthopol_Eval2
END INTERFACE

!----------------------------------------------------------------------------
!                                                          EvalSum@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-17
! summary: Evaluates a series of orthogonal polynomials at one point
!
! This function evaluates the series of polynomials of orders 0 to `n`
! at the point `x`. Entry `coeff(k)` multiplies the polynomial of
! order `k`.
!
! Examples
!
! - [test 1](|classes|AbstractOrthopol1D/examples/OrthopolSpace1D_test_1.F90)

INTERFACE
  MODULE PURE FUNCTION Orthopol_EvalSum1(obj, n, x, coeff) RESULT(ans)
    CLASS(AbstractOrthopolSpace1D_), INTENT(IN) :: obj
    !! orthogonal polynomial space
    INTEGER(I4B), INTENT(IN) :: n
    !! highest order in the series
    REAL(DFP), INTENT(IN) :: x
    !! point of evaluation
    REAL(DFP), INTENT(IN) :: coeff(0:n)
    !! coefficients of the series, indexed from 0 to `n`
    REAL(DFP) :: ans
    !! value of the series at `x`
  END FUNCTION Orthopol_EvalSum1
END INTERFACE

!----------------------------------------------------------------------------
!                                                          EvalSum@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-17
! summary: Evaluates a series of orthogonal polynomials at several points
!
! This function evaluates the series of polynomials of orders 0 to `n`
! at every point in `x`. Entry `coeff(k)` multiplies the polynomial of
! order `k`.
!
! Examples
!
! - [test 1](|classes|AbstractOrthopol1D/examples/OrthopolSpace1D_test_1.F90)

INTERFACE
  MODULE PURE FUNCTION Orthopol_EvalSum2(obj, n, x, coeff) RESULT(ans)
    CLASS(AbstractOrthopolSpace1D_), INTENT(IN) :: obj
    !! orthogonal polynomial space
    INTEGER(I4B), INTENT(IN) :: n
    !! highest order in the series
    REAL(DFP), INTENT(IN) :: x(:)
    !! points of evaluation
    REAL(DFP), INTENT(IN) :: coeff(0:n)
    !! coefficients of the series, indexed from 0 to `n`
    REAL(DFP) :: ans(SIZE(x))
    !! values, `ans(i)` is the series at `x(i)`
  END FUNCTION Orthopol_EvalSum2
END INTERFACE

!----------------------------------------------------------------------------
!                                                   GradientEvalAll@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-17
! summary: Evaluates the gradients of polynomials of orders 0 to n at a point
!
! This function evaluates the first derivatives of the orthogonal
! polynomials of orders 0 to `n` at the point `x`.
!
! It differentiates the recurrence of [[Orthopol_GetRecurrenceCoeff2]].
!
! Examples
!
! - [test 1](|classes|AbstractOrthopol1D/examples/OrthopolSpace1D_test_1.F90)

INTERFACE
  MODULE PURE FUNCTION Orthopol_GradientEvalAll1(obj, n, x) RESULT(ans)
    CLASS(AbstractOrthopolSpace1D_), INTENT(IN) :: obj
    !! orthogonal polynomial space
    INTEGER(I4B), INTENT(IN) :: n
    !! highest order of the polynomials
    REAL(DFP), INTENT(IN) :: x
    !! point of evaluation
    REAL(DFP) :: ans(n + 1)
    !! derivatives, `ans(k + 1)` is for the polynomial of order `k`
  END FUNCTION Orthopol_GradientEvalAll1
END INTERFACE

!----------------------------------------------------------------------------
!                                                    GradientEvalAll@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-17
! summary: Evaluates the gradients of polynomials of orders 0 to n at points
!
! This function evaluates the first derivatives of the orthogonal
! polynomials of orders 0 to `n` at every point in `x`.
!
! It differentiates the recurrence of [[Orthopol_GetRecurrenceCoeff2]].
!
! Examples
!
! - [test 1](|classes|AbstractOrthopol1D/examples/OrthopolSpace1D_test_1.F90)

INTERFACE
  MODULE PURE FUNCTION Orthopol_GradientEvalAll2(obj, n, x) RESULT(ans)
    CLASS(AbstractOrthopolSpace1D_), INTENT(IN) :: obj
    !! orthogonal polynomial space
    INTEGER(I4B), INTENT(IN) :: n
    !! highest order of the polynomials
    REAL(DFP), INTENT(IN) :: x(:)
    !! points of evaluation
    REAL(DFP) :: ans(SIZE(x), n + 1)
    !! derivatives, `ans(i, k + 1)` is for order `k` at `x(i)`
  END FUNCTION Orthopol_GradientEvalAll2
END INTERFACE

!----------------------------------------------------------------------------
!                                                      GradientEval@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-17
! summary: Evaluates the gradient of the polynomial of order n at one point
!
! This function evaluates the first derivative of the orthogonal
! polynomial of order `n` at the point `x`.
!
! It differentiates the recurrence of [[Orthopol_GetRecurrenceCoeff2]].
!
! Examples
!
! - [test 1](|classes|AbstractOrthopol1D/examples/OrthopolSpace1D_test_1.F90)

INTERFACE
  MODULE PURE FUNCTION Orthopol_GradientEval1(obj, n, x) RESULT(ans)
    CLASS(AbstractOrthopolSpace1D_), INTENT(IN) :: obj
    !! orthogonal polynomial space
    INTEGER(I4B), INTENT(IN) :: n
    !! order of the polynomial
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
! summary: Evaluates the gradient of the polynomial of order n at points
!
! This function evaluates the first derivative of the orthogonal
! polynomial of order `n` at every point in `x`.
!
! It differentiates the recurrence of [[Orthopol_GetRecurrenceCoeff2]].
!
! Examples
!
! - [test 1](|classes|AbstractOrthopol1D/examples/OrthopolSpace1D_test_1.F90)

INTERFACE
  MODULE PURE FUNCTION Orthopol_GradientEval2(obj, n, x) RESULT(ans)
    CLASS(AbstractOrthopolSpace1D_), INTENT(IN) :: obj
    !! orthogonal polynomial space
    INTEGER(I4B), INTENT(IN) :: n
    !! order of the polynomial
    REAL(DFP), INTENT(IN) :: x(:)
    !! points of evaluation
    REAL(DFP) :: ans(SIZE(x))
    !! derivatives, `ans(i)` is the derivative at `x(i)`
  END FUNCTION Orthopol_GradientEval2
END INTERFACE

!----------------------------------------------------------------------------
!                                                    GradientEvalSum@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-17
! summary: Evaluates the gradient of a polynomial series at one point
!
! This function evaluates the first derivative of the series of
! polynomials of orders 0 to `n` at the point `x`. Entry `coeff(k)`
! multiplies the polynomial of order `k`.
!
! Examples
!
! - [test 1](|classes|AbstractOrthopol1D/examples/OrthopolSpace1D_test_1.F90)

INTERFACE
  MODULE PURE FUNCTION Orthopol_GradientEvalSum1(obj, n, x, coeff) RESULT(ans)
    CLASS(AbstractOrthopolSpace1D_), INTENT(IN) :: obj
    !! orthogonal polynomial space
    INTEGER(I4B), INTENT(IN) :: n
    !! highest order in the series
    REAL(DFP), INTENT(IN) :: x
    !! point of evaluation
    REAL(DFP), INTENT(IN) :: coeff(0:n)
    !! coefficients of the series, indexed from 0 to `n`
    REAL(DFP) :: ans
    !! derivative of the series at `x`
  END FUNCTION Orthopol_GradientEvalSum1
END INTERFACE

!----------------------------------------------------------------------------
!                                                    GradientEvalSum@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-17
! summary: Evaluates the gradient of a polynomial series at several points
!
! This function evaluates the first derivative of the series of
! polynomials of orders 0 to `n` at every point in `x`. Entry `coeff(k)`
! multiplies the polynomial of order `k`.
!
! Examples
!
! - [test 1](|classes|AbstractOrthopol1D/examples/OrthopolSpace1D_test_1.F90)
!
! See also: [[Orthopol_GradientEvalSum1]]

INTERFACE
  MODULE PURE FUNCTION Orthopol_GradientEvalSum2(obj, n, x, coeff) RESULT(ans)
    CLASS(AbstractOrthopolSpace1D_), INTENT(IN) :: obj
    !! orthogonal polynomial space
    INTEGER(I4B), INTENT(IN) :: n
    !! highest order in the series
    REAL(DFP), INTENT(IN) :: x(:)
    !! points of evaluation
    REAL(DFP), INTENT(IN) :: coeff(0:n)
    !! coefficients of the series, indexed from 0 to `n`
    REAL(DFP) :: ans(SIZE(x))
    !! derivatives, `ans(i)` is the derivative at `x(i)`
  END FUNCTION Orthopol_GradientEvalSum2
END INTERFACE

!----------------------------------------------------------------------------
!                                                    GradientEvalSum@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-17
! summary: Evaluates a derivative of a polynomial series at one point
!
! This function evaluates the derivative of order `k` of the series of
! polynomials of orders 0 to `n` at the point `x`. Entry `coeff(j)`
! multiplies the polynomial of order `j`.
!
! For `k = 0` it returns the value of the series.
!
! Examples
!
! - [test 1](|classes|AbstractOrthopol1D/examples/OrthopolSpace1D_test_1.F90)
!
! See also: [[Orthopol_GradientEvalSum1]]

INTERFACE
  MODULE PURE FUNCTION Orthopol_GradientEvalSum3(obj, n, x, coeff, k) &
    & RESULT(ans)
    CLASS(AbstractOrthopolSpace1D_), INTENT(IN) :: obj
    !! orthogonal polynomial space
    INTEGER(I4B), INTENT(IN) :: n
    !! highest order in the series
    REAL(DFP), INTENT(IN) :: x
    !! point of evaluation
    REAL(DFP), INTENT(IN) :: coeff(0:n)
    !! coefficients of the series, indexed from 0 to `n`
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
! summary: Evaluates a derivative of a polynomial series at several points
!
! This function evaluates the derivative of order `k` of the series of
! polynomials of orders 0 to `n` at every point in `x`. Entry `coeff(j)`
! multiplies the polynomial of order `j`.
!
! For `k = 0` it returns the values of the series.
!
! Examples
!
! - [test 1](|classes|AbstractOrthopol1D/examples/OrthopolSpace1D_test_1.F90)
!
! See also: [[Orthopol_GradientEvalSum1]]

INTERFACE
  MODULE PURE FUNCTION Orthopol_GradientEvalSum4(obj, n, x, coeff, k) &
    & RESULT(ans)
    CLASS(AbstractOrthopolSpace1D_), INTENT(IN) :: obj
    !! orthogonal polynomial space
    INTEGER(I4B), INTENT(IN) :: n
    !! highest order in the series
    REAL(DFP), INTENT(IN) :: x(:)
    !! points of evaluation
    REAL(DFP), INTENT(IN) :: coeff(0:n)
    !! coefficients of the series, indexed from 0 to `n`
    INTEGER(I4B), INTENT(IN) :: k
    !! order of the derivative
    REAL(DFP) :: ans(SIZE(x))
    !! derivatives, `ans(i)` is the derivative at `x(i)`
  END FUNCTION Orthopol_GradientEvalSum4
END INTERFACE

!----------------------------------------------------------------------------
!                                                          Transform@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-13
! summary: Computes the discrete transform of nodal values
!
! This function converts the nodal values `coeff` at the quadrature
! points `x` into modal values. The modal values are the coefficients
! of the polynomial expansion of orders 0 to `n`.
!
! The norm in the formula uses the same quadrature rule.
! The result is therefore right for every rule, and the implementation
! in this type does not use `quadType`.
!
! Formula:
!   $$ ans(j) = \frac{\sum_i w_i P_j(x_i) f(x_i)}
!   {\sum_i w_i P_j(x_i)^2} $$
!
! Examples
!
! - [test 1](|classes|AbstractOrthopol1D/examples/OrthopolSpace1D_test_1.F90)
!
! See also: [[Orthopol_Transform2]], [[Orthopol_InvTransform1]]

INTERFACE
  MODULE PURE FUNCTION Orthopol_Transform1(obj, n, coeff, x, w, quadType) &
    & RESULT(ans)
    CLASS(AbstractOrthopolSpace1D_), INTENT(IN) :: obj
    !! orthogonal polynomial space
    INTEGER(I4B), INTENT(IN) :: n
    !! highest order of the polynomials
    REAL(DFP), INTENT(IN) :: coeff(0:n)
    !! nodal values at the quadrature points
    REAL(DFP), INTENT(IN) :: x(0:n)
    !! quadrature points
    REAL(DFP), INTENT(IN) :: w(0:n)
    !! quadrature weights
    INTEGER(I4B), INTENT(IN) :: quadType
    !! quadrature type: Gauss, GaussLobatto, GaussRadauLeft, or
    !! GaussRadauRight
    REAL(DFP) :: ans(0:n)
    !! modal values, that is, the expansion coefficients
  END FUNCTION Orthopol_Transform1
END INTERFACE

!----------------------------------------------------------------------------
!                                                         Transform@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-13
! summary: Computes the discrete transform of a function
!
! This function samples the function `f` at the quadrature points
! on the interval from `x1` to `x2`. It returns the modal values, that
! is, the coefficients of the polynomial expansion of orders 0 to `n`.
!
! It takes `n + 1` quadrature points from `GetQuadrature` and maps them
! from `[-1, 1]` to the interval.
!
! Examples
!
! - [test 1](|classes|AbstractOrthopol1D/examples/OrthopolSpace1D_test_1.F90)
!
! See also: [[Orthopol_Transform1]], [[Orthopol_InvTransform1]]

INTERFACE
  MODULE FUNCTION Orthopol_Transform2(obj, n, f, quadType, x1, x2) &
    RESULT(ans)
    CLASS(AbstractOrthopolSpace1D_), INTENT(IN) :: obj
    !! orthogonal polynomial space
    INTEGER(I4B), INTENT(IN) :: n
    !! highest order of the polynomials
    PROCEDURE(iface_1DFunction), POINTER, INTENT(IN) :: f
    !! function of one real variable
    INTEGER(I4B), INTENT(IN) :: quadType
    !! quadrature type: Gauss, GaussLobatto, GaussRadau,
    !! GaussRadauLeft, or GaussRadauRight
    REAL(DFP), INTENT(IN) :: x1
    !! left end of the interval
    REAL(DFP), INTENT(IN) :: x2
    !! right end of the interval
    REAL(DFP) :: ans(0:n)
    !! modal values, that is, the expansion coefficients
  END FUNCTION Orthopol_Transform2
END INTERFACE

!----------------------------------------------------------------------------
!                                                      InvTransform@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-13
! summary: Evaluates the polynomial expansion at one point
!
! This function is the inverse of the discrete transform. It sums the
! polynomials of orders 0 to `n`, weighted by the modal values `coeff`,
! at the point `x`.
!
! Examples
!
! - [test 1](|classes|AbstractOrthopol1D/examples/OrthopolSpace1D_test_1.F90)
!
! See also: [[Orthopol_Transform1]], [[Orthopol_InvTransform2]]

INTERFACE
  MODULE PURE FUNCTION Orthopol_InvTransform1(obj, n, coeff, x) &
    & RESULT(ans)
    CLASS(AbstractOrthopolSpace1D_), INTENT(IN) :: obj
    !! orthogonal polynomial space
    INTEGER(I4B), INTENT(IN) :: n
    !! highest order of the polynomials
    REAL(DFP), INTENT(IN) :: coeff(0:n)
    !! modal values, that is, the `n + 1` expansion coefficients
    REAL(DFP), INTENT(IN) :: x
    !! point in physical space
    REAL(DFP) :: ans
    !! value of the expansion at `x`
  END FUNCTION Orthopol_InvTransform1
END INTERFACE

!----------------------------------------------------------------------------
!                                                      InvTransform@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-13
! summary: Evaluates the polynomial expansion at several points
!
! This function is the inverse of the discrete transform. It sums the
! polynomials of orders 0 to `n`, weighted by the modal values `coeff`,
! at every point in `x`.
!
! Examples
!
! - [test 1](|classes|AbstractOrthopol1D/examples/OrthopolSpace1D_test_1.F90)
!
! See also: [[Orthopol_Transform1]], [[Orthopol_InvTransform1]]

INTERFACE
  MODULE PURE FUNCTION Orthopol_InvTransform2(obj, n, coeff, x) &
    & RESULT(ans)
    CLASS(AbstractOrthopolSpace1D_), INTENT(IN) :: obj
    !! orthogonal polynomial space
    INTEGER(I4B), INTENT(IN) :: n
    !! highest order of the polynomials
    REAL(DFP), INTENT(IN) :: coeff(0:n)
    !! modal values, that is, the `n + 1` expansion coefficients
    REAL(DFP), INTENT(IN) :: x(:)
    !! points in physical space
    REAL(DFP) :: ans(SIZE(x))
    !! values of the expansion, `ans(i)` is the value at `x(i)`
  END FUNCTION Orthopol_InvTransform2
END INTERFACE

!----------------------------------------------------------------------------
!                                                      GradientCoeff@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-13
! summary: Returns the coefficients of the gradient of an expansion
!
! This function takes the expansion coefficients `coeff` of a function.
! It returns the expansion coefficients of the derivative of that
! function in the same polynomial basis.
!
! The last entry, `ans(n)`, is zero.
!
! Examples
!
! - [test 1](|classes|AbstractOrthopol1D/examples/OrthopolSpace1D_test_1.F90)
!
! See also: [[Orthopol_Transform1]], [[Orthopol_DMatrix]]

INTERFACE
  MODULE PURE FUNCTION Orthopol_GradientCoeff(obj, n, coeff) RESULT(ans)
    CLASS(AbstractOrthopolSpace1D_), INTENT(IN) :: obj
    !! orthogonal polynomial space
    INTEGER(I4B), INTENT(IN) :: n
    !! highest order of the polynomials
    REAL(DFP), INTENT(IN) :: coeff(0:n)
    !! expansion coefficients of the function, for example from
    !! `Transform`
    REAL(DFP) :: ans(0:n)
    !! expansion coefficients of the derivative
  END FUNCTION Orthopol_GradientCoeff
END INTERFACE

!----------------------------------------------------------------------------
!                                                            DMatrix@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-13
! summary: Returns the differentiation matrix at the quadrature points
!
! This function returns the differentiation matrix `D`.
! `D` maps nodal values at the quadrature points `x` to the values of
! the derivative at the same points.
!
! The implementation in this type works for any distinct points.
! It does not use `quadType`.
!
! Formula:
!   $$ D_{ij} = \frac{p_i}{p_j (x_i - x_j)}, \quad
!   D_{ii} = -\sum_{j \ne i} D_{ij}, \quad
!   p_i = \prod_{j \ne i} (x_i - x_j) $$
!
! Examples
!
! - [test 1](|classes|AbstractOrthopol1D/examples/OrthopolSpace1D_test_1.F90)
!
! See also: [[Orthopol_GradientCoeff]]

INTERFACE
  MODULE PURE FUNCTION Orthopol_DMatrix(obj, n, x, quadType) RESULT(ans)
    CLASS(AbstractOrthopolSpace1D_), INTENT(IN) :: obj
    !! orthogonal polynomial space
    INTEGER(I4B), INTENT(IN) :: n
    !! highest order of the polynomials
    REAL(DFP), INTENT(IN) :: x(0:n)
    !! quadrature points
    INTEGER(I4B), INTENT(IN) :: quadType
    !! quadrature type: Gauss or GaussLobatto
    REAL(DFP) :: ans(0:n, 0:n)
    !! differentiation matrix of size `(n + 1) x (n + 1)`
  END FUNCTION Orthopol_DMatrix
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE AbstractOrthopolSpace1D_Class
