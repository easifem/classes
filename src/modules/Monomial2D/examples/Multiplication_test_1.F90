!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Product of two 2D monomials with the operator *
!
! obj1 * obj2 adds the powers: x^a y^b * x^c y^d = x^(a+c) y^(b+d).
! The result takes the variable names of obj1.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE Monomial2D_Class, ONLY: Monomial2D_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(Monomial2D_) :: f, g

CALL e%SetQuietMode(math%yes)

CALL f%Initiate(n1=1, n2=2, varname1="x", varname2="y")
CALL g%Initiate(n1=3, n2=0, varname1="x", varname2="y")

! Test 1: powers add up
BLOCK
  TYPE(Monomial2D_) :: h
  h = f * g
  CALL OK(ALL(h%GetDegree() .EQ. [4, 2]), "degree of f*g")
END BLOCK

! Test 2: value of the product is the product of the values
BLOCK
  TYPE(Monomial2D_) :: h
  REAL(DFP) :: x, y
  x = 1.5_DFP
  y = -2.0_DFP
  h = f * g
  CALL OK(ABS(h%EvalScalar(x, y) - f%EvalScalar(x, y) * g%EvalScalar(x, y)) &
          .LT. tol, "value of f*g")
END BLOCK

! Test 3: the result keeps the variable names
BLOCK
  TYPE(Monomial2D_) :: h
  TYPE(String) :: varname(2)
  h = g * f
  varname = h%GetVarname()
  CALL OK(varname(1)%chars() .EQ. "x" .AND. varname(2)%chars() .EQ. "y", &
          "variable names")
END BLOCK

END PROGRAM main
