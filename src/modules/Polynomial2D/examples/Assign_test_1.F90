!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Assign a polynomial, monomial or scalar to a 2D polynomial
!
! ASSIGNMENT(=) sets a Polynomial2D_ from
!
! - another Polynomial2D_ (a copy),
! - a Monomial2D_ (one term with coefficient 1),
! - an integer or real scalar (a constant in the variables x and y).

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Monomial2D_Class, ONLY: Monomial2D_
USE Polynomial2D_Class, ONLY: Polynomial2D_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP), PARAMETER :: x0 = 2.0_DFP, y0 = 3.0_DFP

CALL e%SetQuietMode(math%yes)

! Test 1: copy a polynomial, p = 1 + 2 s t
BLOCK
  TYPE(Polynomial2D_) :: p, r
  INTEGER(I4B) :: degree(2, 2)
  TYPE(String) :: varname(2)
  degree(:, 1) = [0, 1]
  degree(:, 2) = [0, 1]
  CALL p%Initiate(coeff=[1.0_DFP, 2.0_DFP], degree=degree, &
                  varname1="s", varname2="t")
  r = p
  CALL OK(ALL(r%GetDegree() .EQ. degree), "copy: degree")
  CALL OK(ALL(ABS(r%GetCoeff() - [1.0_DFP, 2.0_DFP]) .LT. tol), &
          "copy: coefficients")
  CALL OK(ABS(r%EvalScalar(x0, y0) - 13.0_DFP) .LT. tol, &
          "copy: value")
  varname = r%GetVarname()
  CALL OK(varname(1)%chars() .EQ. "s", "copy: varname")
END BLOCK

! Test 2: from a monomial, x^2 y
BLOCK
  TYPE(Polynomial2D_) :: r
  TYPE(Monomial2D_) :: m
  CALL m%Initiate(n1=2, n2=1, varname1="x", varname2="y")
  r = m
  CALL OK(SIZE(r%GetCoeff()) .EQ. 1, "monomial: one term")
  CALL OK(ABS(r%EvalScalar(x0, y0) - 12.0_DFP) .LT. tol, &
          "monomial: value")
END BLOCK

! Test 3: from a real and from an integer
BLOCK
  TYPE(Polynomial2D_) :: r
  r = 2.5_DFP
  CALL OK(ABS(r%EvalScalar(x0, y0) - 2.5_DFP) .LT. tol, "real")
  CALL OK(r%GetOrder() .EQ. 0, "real: order 0")
  r = 7_I4B
  CALL OK(ABS(r%EvalScalar(x0, y0) - 7.0_DFP) .LT. tol, "integer")
END BLOCK

! Test 4: assigning over a polynomial with more terms
BLOCK
  TYPE(Polynomial2D_) :: p, r
  INTEGER(I4B) :: degree(3, 2)
  degree(:, 1) = [0, 1, 2]
  degree(:, 2) = [0, 0, 0]
  CALL r%Initiate(coeff=[1.0_DFP, 1.0_DFP, 1.0_DFP], degree=degree, &
                  varname1="x", varname2="y")
  p = 4.0_DFP
  r = p
  CALL OK(SIZE(r%GetCoeff()) .EQ. 1, "smaller copy: one term")
  CALL OK(ABS(r%EvalScalar(x0, y0) - 4.0_DFP) .LT. tol, &
          "smaller copy: value")
END BLOCK

! Test 5: assigning an empty polynomial empties the target
BLOCK
  TYPE(Polynomial2D_) :: p, r
  r = 4.0_DFP
  r = p
  CALL OK(SIZE(r%GetCoeff()) .EQ. 0, "empty copy: no terms")
END BLOCK

END PROGRAM main
