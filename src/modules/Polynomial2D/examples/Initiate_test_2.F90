!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: Initiate a 2D polynomial without terms
!
! Initiate accepts coeff of size 0 and degree of shape (0, 2). The
! polynomial then has no terms, and its value is 0 everywhere. The
! operators accept such a polynomial, and also one that was never
! initiated.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Monomial2D_Class, ONLY: Monomial2D_
USE Polynomial2D_Class, ONLY: OPERATOR(*)
USE Polynomial2D_Class, ONLY: OPERATOR(+)
USE Polynomial2D_Class, ONLY: OPERATOR(-)
USE Polynomial2D_Class, ONLY: Polynomial2D_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP), PARAMETER :: x0 = 2.0_DFP, y0 = 3.0_DFP
REAL(DFP) :: coeff0(0)
INTEGER(I4B) :: degree0(0, 2)
INTEGER(I4B) :: degree(2, 2)
TYPE(Polynomial2D_) :: p, q
TYPE(Monomial2D_) :: m

CALL e%SetQuietMode(math%yes)

! p = 1 + 2 x y has the value 13 at (2, 3), q is never initiated
degree(:, 1) = [0, 1]
degree(:, 2) = [0, 1]
CALL p%Initiate(coeff=[1.0_DFP, 2.0_DFP], degree=degree, &
                varname1="x", varname2="y")
CALL m%Initiate(n1=1, n2=0, varname1="x", varname2="y")

! Test 1: no terms
BLOCK
  TYPE(Polynomial2D_) :: obj
  TYPE(String) :: varname(2)
  CALL obj%Initiate(coeff=coeff0, degree=degree0, varname1="s", &
                    varname2="t")
  CALL OK(SIZE(obj%GetCoeff()) .EQ. 0, "empty: no coefficients")
  CALL OK(ALL(SHAPE(obj%GetDegree()) .EQ. [0, 2]), "empty: degree")
  CALL OK(obj%GetOrder() .EQ. 0, "empty: order")
  CALL OK(ABS(obj%EvalScalar(x0, y0)) .LT. tol, "empty: value")
  varname = obj%GetVarname()
  CALL OK(varname(1)%chars() .EQ. "s", "empty: varname 1")
  CALL OK(varname(2)%chars() .EQ. "t", "empty: varname 2")
END BLOCK

! Test 2: a second call without terms removes the old terms
BLOCK
  TYPE(Polynomial2D_) :: obj
  CALL obj%Initiate(coeff=[1.0_DFP, 2.0_DFP], degree=degree, &
                    varname1="x", varname2="y")
  CALL obj%Initiate(coeff=coeff0, degree=degree0, varname1="x", &
                    varname2="y")
  CALL OK(SIZE(obj%GetCoeff()) .EQ. 0, "re-initiate: no terms")
  CALL OK(ABS(obj%EvalScalar(x0, y0)) .LT. tol, "re-initiate: value")
END BLOCK

! Test 3: products with an empty polynomial are empty
BLOCK
  TYPE(Polynomial2D_) :: r
  r = p * q
  CALL OK(SIZE(r%GetCoeff()) .EQ. 0, "p * q")
  r = q * p
  CALL OK(SIZE(r%GetCoeff()) .EQ. 0, "q * p")
  r = q * m
  CALL OK(SIZE(r%GetCoeff()) .EQ. 0, "q * m")
  r = m * q
  CALL OK(SIZE(r%GetCoeff()) .EQ. 0, "m * q")
  r = 2.0_DFP * q
  CALL OK(SIZE(r%GetCoeff()) .EQ. 0, "2 * q")
END BLOCK

! Test 4: sums and differences with an empty polynomial
BLOCK
  TYPE(Polynomial2D_) :: r
  r = q + q
  CALL OK(SIZE(r%GetCoeff()) .EQ. 0, "q + q")
  r = p + q
  CALL OK(ABS(r%EvalScalar(x0, y0) - 13.0_DFP) .LT. tol, "p + q")
  r = q - p
  CALL OK(ABS(r%EvalScalar(x0, y0) + 13.0_DFP) .LT. tol, "q - p")
  r = q + m
  CALL OK(ABS(r%EvalScalar(x0, y0) - 2.0_DFP) .LT. tol, "q + m")
  r = m - q
  CALL OK(ABS(r%EvalScalar(x0, y0) - 2.0_DFP) .LT. tol, "m - q")
  r = q + 5.0_DFP
  CALL OK(ABS(r%EvalScalar(x0, y0) - 5.0_DFP) .LT. tol, "q + 5")
END BLOCK

END PROGRAM main
