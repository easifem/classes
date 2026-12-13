!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Partial derivative of a 2D polynomial as a new polynomial
!
! Grad(dim) returns dp/dx (dim = 1) or dp/dy (dim = 2) as a new
! Polynomial2D_. The operator .Grad. does the same: obj .Grad. dim.
!
! For p = 1 + 2x + 3x^2 y:
!
!   dp/dx = 2 + 6 x y
!   dp/dy = 3 x^2

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Polynomial2D_Class, ONLY: Polynomial2D_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(Polynomial2D_) :: obj
INTEGER(I4B) :: degree(3, 2)

CALL e%SetQuietMode(math%yes)

degree(:, 1) = [0, 1, 2]
degree(:, 2) = [0, 0, 1]
CALL obj%Initiate(coeff=[1.0_DFP, 2.0_DFP, 3.0_DFP], degree=degree, &
                  varname1="x", varname2="y")

! Test 1: dp/dx = 2 + 6xy; the two constant terms are merged
BLOCK
  TYPE(Polynomial2D_) :: dp
  INTEGER(I4B), ALLOCATABLE :: d(:, :)
  dp = obj%Grad(dim=1)
  d = dp%GetDegree()
  CALL OK(SIZE(d, 1) .EQ. 2, "dp/dx: two terms")
  CALL OK(ALL(d(:, 1) .EQ. [0, 1]) .AND. ALL(d(:, 2) .EQ. [0, 1]), &
          "dp/dx: degrees")
  CALL OK(ALL(ABS(dp%GetCoeff() - [2.0_DFP, 6.0_DFP]) .LT. tol), &
          "dp/dx: coefficients")
END BLOCK

! Test 2: dp/dy = 3x^2, checked by value
BLOCK
  TYPE(Polynomial2D_) :: dp
  dp = obj%Grad(dim=2)
  CALL OK(ABS(dp%EvalScalar(x=2.0_DFP, y=3.0_DFP) - 12.0_DFP) &
          .LT. tol, "dp/dy at (2, 3)")
  CALL OK(dp%GetOrder() .EQ. 2, "dp/dy: order 2")
END BLOCK

! Test 3: operator form
BLOCK
  TYPE(Polynomial2D_) :: dp
  dp = obj .Grad. 1
  CALL OK(ABS(dp%EvalScalar(x=2.0_DFP, y=3.0_DFP) - 38.0_DFP) &
          .LT. tol, ".Grad. 1 at (2, 3)")
END BLOCK

! Test 4: the derivative keeps the variable names
BLOCK
  TYPE(Polynomial2D_) :: f, df
  INTEGER(I4B) :: d1(1, 2)
  TYPE(String) :: varname(2)
  d1(1, :) = [1, 2]
  CALL f%Initiate(coeff=[1.0_DFP], degree=d1, varname1="s", &
                  varname2="t")
  df = f%Grad(dim=2)
  varname = df%GetVarname()
  CALL OK(varname(1)%chars() .EQ. "s", "varname 1 kept")
  CALL OK(varname(2)%chars() .EQ. "t", "varname 2 kept")
END BLOCK

CALL obj%DEALLOCATE()

END PROGRAM main
