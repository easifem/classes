!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Monomial part of the derivative of a 2D monomial
!
! Grad(dim) and the operator .Grad. return a new Monomial2D_. For
! dim = 1 its powers are (n1 - 1, n2); for dim = 2 they are
! (n1, n2 - 1). The variable names are kept.
!
! A Monomial2D_ has no coefficient, so the factor n1 (or n2) of the
! derivative is not in the result. Use EvalGradient for the value of
! the derivative.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE Monomial2D_Class, ONLY: Monomial2D_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(Monomial2D_) :: obj

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(n1=2, n2=3, varname1="x", varname2="y")

! Test 1: derivative along x
BLOCK
  TYPE(Monomial2D_) :: ans
  ans = obj%Grad(dim=1)
  CALL OK(ALL(ans%GetDegree() .EQ. [1, 3]), "dim 1: degree")
END BLOCK

! Test 2: derivative along y with the operator .Grad.
BLOCK
  TYPE(Monomial2D_) :: ans
  TYPE(String) :: varname(2)
  ans = obj.Grad. 2
  varname = ans%GetVarname()
  CALL OK(ALL(ans%GetDegree() .EQ. [2, 2]), "dim 2: degree")
  CALL OK(varname(1)%chars() .EQ. "x" .AND. varname(2)%chars() .EQ. "y", &
          "dim 2: variable names kept")
END BLOCK

END PROGRAM main
