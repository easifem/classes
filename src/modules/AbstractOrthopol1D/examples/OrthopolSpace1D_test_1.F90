!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Define a child of AbstractOrthopolSpace1D_ and use its methods
!
! A child type must implement the deferred methods, which depend on the
! polynomial family. The methods for evaluation, transform and
! differentiation come from AbstractOrthopolSpace1D_.
!
! The child MySpace1D_ takes the family data from a Jacobi space with
! alpha = 1 and beta = 0. It overrides no other method, so the test
! checks the methods of AbstractOrthopolSpace1D_. The polynomials are:
!
! P_0 = 1, P_1 = (3x + 1)/2, P_2 = (5x^2 + 2x - 1)/2

MODULE MySpace1D_Class
USE AbstractOrthopolSpace1D_Class, ONLY: AbstractOrthopolSpace1D_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE JacobiSpace1D_Class, ONLY: JacobiSpace1D_
IMPLICIT NONE
PRIVATE

PUBLIC :: MySpace1D_

TYPE, EXTENDS(AbstractOrthopolSpace1D_) :: MySpace1D_
  TYPE(JacobiSpace1D_) :: family
  !! supplies the data of the polynomial family
CONTAINS
  PROCEDURE, PUBLIC, PASS(obj) :: GetRecurrenceCoeff
  !! recurrence coefficients of monic polynomials
  PROCEDURE, PUBLIC, PASS(obj) :: GetRecurrenceCoeff2
  !! recurrence coefficients of standard polynomials
  PROCEDURE, PUBLIC, PASS(obj) :: GetAlpha
  !! coefficient alpha
  PROCEDURE, PUBLIC, PASS(obj) :: GetBeta
  !! coefficient beta
  PROCEDURE, PUBLIC, PASS(obj) :: GetLeadingCoeff
  !! leading coefficient
  PROCEDURE, PUBLIC, PASS(obj) :: GetLeadingCoeffRatio
  !! ratio of leading coefficients
  PROCEDURE, PUBLIC, PASS(obj) :: GetNormSqr
  !! squared norm
  PROCEDURE, PUBLIC, PASS(obj) :: GetNormSqr2
  !! squared norms of orders 0 to n
  PROCEDURE, PUBLIC, PASS(obj) :: GetNormSqrRatio
  !! ratio of squared norms
  PROCEDURE, PUBLIC, PASS(obj) :: GetZeros
  !! zeros
  PROCEDURE, PUBLIC, PASS(obj) :: GetQuadrature
  !! quadrature points and weights
END TYPE MySpace1D_

CONTAINS

PURE FUNCTION GetRecurrenceCoeff(obj, n) RESULT(ans)
  CLASS(MySpace1D_), INTENT(IN) :: obj
  INTEGER(I4B), INTENT(IN) :: n
  REAL(DFP) :: ans(0:n - 1, 1:2)
  ans = obj%family%GetRecurrenceCoeff(n=n)
END FUNCTION GetRecurrenceCoeff

PURE FUNCTION GetRecurrenceCoeff2(obj, n) RESULT(ans)
  CLASS(MySpace1D_), INTENT(IN) :: obj
  INTEGER(I4B), INTENT(IN) :: n
  REAL(DFP) :: ans(0:n - 1, 1:3)
  ans = obj%family%GetRecurrenceCoeff2(n=n)
END FUNCTION GetRecurrenceCoeff2

PURE FUNCTION GetAlpha(obj, n) RESULT(ans)
  CLASS(MySpace1D_), INTENT(IN) :: obj
  INTEGER(I4B), INTENT(IN) :: n
  REAL(DFP) :: ans
  ans = obj%family%GetAlpha(n=n)
END FUNCTION GetAlpha

PURE FUNCTION GetBeta(obj, n) RESULT(ans)
  CLASS(MySpace1D_), INTENT(IN) :: obj
  INTEGER(I4B), INTENT(IN) :: n
  REAL(DFP) :: ans
  ans = obj%family%GetBeta(n=n)
END FUNCTION GetBeta

PURE FUNCTION GetLeadingCoeff(obj, n) RESULT(ans)
  CLASS(MySpace1D_), INTENT(IN) :: obj
  INTEGER(I4B), INTENT(IN) :: n
  REAL(DFP) :: ans
  ans = obj%family%GetLeadingCoeff(n=n)
END FUNCTION GetLeadingCoeff

PURE FUNCTION GetLeadingCoeffRatio(obj, n) RESULT(ans)
  CLASS(MySpace1D_), INTENT(IN) :: obj
  INTEGER(I4B), INTENT(IN) :: n
  REAL(DFP) :: ans
  ans = obj%family%GetLeadingCoeffRatio(n=n)
END FUNCTION GetLeadingCoeffRatio

PURE FUNCTION GetNormSqr(obj, n) RESULT(ans)
  CLASS(MySpace1D_), INTENT(IN) :: obj
  INTEGER(I4B), INTENT(IN) :: n
  REAL(DFP) :: ans
  ans = obj%family%GetNormSqr(n=n)
END FUNCTION GetNormSqr

PURE FUNCTION GetNormSqr2(obj, n) RESULT(ans)
  CLASS(MySpace1D_), INTENT(IN) :: obj
  INTEGER(I4B), INTENT(IN) :: n
  REAL(DFP) :: ans(0:n)
  ans = obj%family%GetNormSqr2(n=n)
END FUNCTION GetNormSqr2

PURE FUNCTION GetNormSqrRatio(obj, n) RESULT(ans)
  CLASS(MySpace1D_), INTENT(IN) :: obj
  INTEGER(I4B), INTENT(IN) :: n
  REAL(DFP) :: ans
  ans = obj%family%GetNormSqrRatio(n=n)
END FUNCTION GetNormSqrRatio

FUNCTION GetZeros(obj, n) RESULT(ans)
  CLASS(MySpace1D_), INTENT(IN) :: obj
  INTEGER(I4B), INTENT(IN) :: n
  REAL(DFP) :: ans(n)
  ans = obj%family%GetZeros(n=n)
END FUNCTION GetZeros

FUNCTION GetQuadrature(obj, n, quadType) RESULT(ans)
  CLASS(MySpace1D_), INTENT(IN) :: obj
  INTEGER(I4B), INTENT(IN) :: n
  INTEGER(I4B), INTENT(IN) :: quadType
  REAL(DFP) :: ans(n, 2)
  ans = obj%family%GetQuadrature(n=n, quadType=quadType)
END FUNCTION GetQuadrature

END MODULE MySpace1D_Class

!----------------------------------------------------------------------------
!                                                                       main
!----------------------------------------------------------------------------

PROGRAM main
USE BaseType, ONLY: iface_1DFunction
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: qp => TypeQuadratureOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE JacobiSpace1D_Class, ONLY: JacobiSpace1D
USE MySpace1D_Class, ONLY: MySpace1D_
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: n = 2
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), PARAMETER :: x(4) = [-1.0_DFP, -0.3_DFP, 0.5_DFP, 1.0_DFP]
REAL(DFP), PARAMETER :: coeff(0:n) = [2.0_DFP, -1.0_DFP, 3.0_DFP]
TYPE(MySpace1D_) :: obj
REAL(DFP) :: p(4, 0:n), dp(4, 0:n)
INTEGER(I4B) :: ii

CALL e%SetQuietMode(math%yes)

obj%family = JacobiSpace1D(alpha=1.0_DFP, beta=0.0_DFP)

! exact values and derivatives of P_0, P_1, P_2
p(:, 0) = 1.0_DFP
p(:, 1) = 0.5_DFP * (3.0_DFP * x + 1.0_DFP)
p(:, 2) = 0.5_DFP * (5.0_DFP * x**2 + 2.0_DFP * x - 1.0_DFP)
dp(:, 0) = 0.0_DFP
dp(:, 1) = 1.5_DFP
dp(:, 2) = 5.0_DFP * x + 1.0_DFP

! Test 1: values of the polynomials
CALL OK(ALL(ABS(obj%EvalAll(n=n, x=x) - p) .LT. tol), "EvalAll, points")
CALL OK(ALL(ABS(obj%Eval(n=n, x=x) - p(:, n)) .LT. tol), "Eval, points")
CALL OK(ALL(ABS(obj%EvalAll(n=n, x=x(2)) - p(2, :)) .LT. tol), &
        "EvalAll, one point")
CALL OK(ABS(obj%Eval(n=n, x=x(2)) - p(2, n)) .LT. tol, "Eval, one point")
CALL OK(ALL(ABS(obj%EvalAll(n=0_I4B, x=x) - 1.0_DFP) .LT. tol), &
        "EvalAll, order 0")

! Test 2: first derivatives of the polynomials
CALL OK(ALL(ABS(obj%GradientEvalAll(n=n, x=x) - dp) .LT. tol), &
        "GradientEvalAll, points")
CALL OK(ALL(ABS(obj%GradientEval(n=n, x=x) - dp(:, n)) .LT. tol), &
        "GradientEval, points")
CALL OK(ALL(ABS(obj%GradientEvalAll(n=n, x=x(2)) - dp(2, :)) .LT. tol), &
        "GradientEvalAll, one point")
CALL OK(ABS(obj%GradientEval(n=n, x=x(2)) - dp(2, n)) .LT. tol, &
        "GradientEval, one point")

! Test 3: series sum_j coeff(j) P_j, its derivatives, and InvTransform
BLOCK
  REAL(DFP) :: val(4), dval(4)

  val = MATMUL(p, coeff)
  dval = MATMUL(dp, coeff)

  CALL OK(ALL(ABS(obj%EvalSum(n=n, x=x, coeff=coeff) - val) .LT. tol), &
          "EvalSum, points")
  CALL OK(ABS(obj%EvalSum(n=n, x=x(2), coeff=coeff) - val(2)) .LT. tol, &
          "EvalSum, one point")
  CALL OK(ALL(ABS(obj%InvTransform(n=n, coeff=coeff, x=x) - val) &
              .LT. tol), "InvTransform, points")
  CALL OK(ABS(obj%InvTransform(n=n, coeff=coeff, x=x(2)) - val(2)) &
          .LT. tol, "InvTransform, one point")

  CALL OK(ALL(ABS(obj%GradientEvalSum(n=n, x=x, coeff=coeff) - dval) &
              .LT. tol), "GradientEvalSum, points")
  CALL OK(ABS(obj%GradientEvalSum(n=n, x=x(2), coeff=coeff) - dval(2)) &
          .LT. tol, "GradientEvalSum, one point")

  ! second derivative: 3 * P_2'' = 15, third derivative: 0
  CALL OK(ALL(ABS(obj%GradientEvalSum(n=n, x=x, coeff=coeff, k=2_I4B) &
                  - 15.0_DFP) .LT. tol), "second derivative, points")
  CALL OK(ABS(obj%GradientEvalSum(n=n, x=x(2), coeff=coeff, k=2_I4B) &
              - 15.0_DFP) .LT. tol, "second derivative, one point")
  CALL OK(ALL(ABS(obj%GradientEvalSum(n=n, x=x, coeff=coeff, k=3_I4B)) &
              .LT. tol), "third derivative is zero")
END BLOCK

! Test 4: Transform gives back the coefficients of the series
BLOCK
  INTEGER(I4B) :: quadType(2)
  REAL(DFP) :: quad(0:n, 2), fval(0:n), ans(0:n)

  quadType = [qp%Gauss, qp%GaussLobatto]
  DO ii = 1, 2
    quad = obj%GetQuadrature(n=n + 1_I4B, quadType=quadType(ii))
    fval = obj%EvalSum(n=n, x=quad(:, 1), coeff=coeff)
    ans = obj%Transform(n=n, coeff=fval, x=quad(:, 1), w=quad(:, 2), &
                        quadType=quadType(ii))
    CALL OK(ALL(ABS(ans - coeff) .LT. tol), "Transform of nodal values")
  END DO
END BLOCK

! Test 5: Transform of f(y) = y*y on [0, 2], where y = 1 + x
BLOCK
  PROCEDURE(iface_1DFunction), POINTER :: f
  REAL(DFP) :: ans(0:n)

  f => SquareFunc
  ans = obj%Transform(n=n, f=f, quadType=qp%Gauss, x1=0.0_DFP, &
                      x2=2.0_DFP)
  CALL OK(ALL(ABS(MATMUL(p, ans) - (1.0_DFP + x)**2) .LT. tol), &
          "Transform of a function")
END BLOCK

! Test 6: GradientCoeff gives the series of the derivative. The order 4
! uses all terms of the recurrence.
BLOCK
  INTEGER(I4B), PARAMETER :: m = 4
  REAL(DFP), PARAMETER :: &
    c(0:m) = [2.0_DFP, -1.0_DFP, 3.0_DFP, 0.5_DFP, -2.0_DFP]
  REAL(DFP) :: dc(0:m)

  dc = obj%GradientCoeff(n=m, coeff=c)
  CALL OK(ALL(ABS(obj%EvalSum(n=m, x=x, coeff=dc) &
                  - obj%GradientEvalSum(n=m, x=x, coeff=c)) .LT. tol), &
          "GradientCoeff")
  CALL OK(ABS(dc(m)) .LT. tol, "GradientCoeff, last entry is zero")
END BLOCK

! Test 7: DMatrix differentiates x^3 exactly at 4 points
BLOCK
  REAL(DFP) :: dmat(4, 4)

  dmat = obj%DMatrix(n=3_I4B, x=x, quadType=qp%GaussLobatto)
  CALL OK(ALL(ABS(MATMUL(dmat, x**3) - 3.0_DFP * x**2) .LT. tol), &
          "DMatrix times x^3")
  CALL OK(ALL(ABS(SUM(dmat, 2)) .LT. tol), "rows of DMatrix sum to zero")
END BLOCK

CONTAINS

PURE FUNCTION SquareFunc(y) RESULT(ans)
  REAL(DFP), INTENT(IN) :: y
  REAL(DFP) :: ans
  ans = y * y
END FUNCTION SquareFunc

END PROGRAM main
