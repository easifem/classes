!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Initiate a 2D monomial from powers or from two 1D monomials
!
! Initiate(n1, n2, varname1, varname2) makes x^n1 * y^n2.
! Initiate(f1, f2) makes the product of the 1D monomials f1 (first
! variable) and f2 (second variable).

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE Monomial1D_Class, ONLY: Monomial1D
USE Monomial1D_Class, ONLY: Monomial1D_
USE Monomial2D_Class, ONLY: Monomial2D_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: from powers and variable names
BLOCK
  TYPE(Monomial2D_) :: obj
  TYPE(String) :: varname(2), astr
  CALL obj%Initiate(n1=2, n2=3, varname1="x", varname2="y")
  varname = obj%GetVarname()
  astr = obj%GetStringForUID()
  CALL OK(ALL(obj%GetDegree() .EQ. [2, 3]), "powers: degree")
  CALL OK(varname(1)%chars() .EQ. "x", "powers: varname 1")
  CALL OK(varname(2)%chars() .EQ. "y", "powers: varname 2")
  CALL OK(astr%chars() .EQ. "x^2*y^3", "powers: uid string")
END BLOCK

! Test 2: from two 1D monomials
BLOCK
  TYPE(Monomial2D_) :: obj
  TYPE(Monomial1D_) :: f1, f2
  TYPE(String) :: varname(2)
  f1 = Monomial1D(degree=1, varname="s")
  f2 = Monomial1D(degree=4, varname="t")
  CALL obj%Initiate(f1=f1, f2=f2)
  varname = obj%GetVarname()
  CALL OK(ALL(obj%GetDegree() .EQ. [1, 4]), "1D monomials: degree")
  CALL OK(varname(1)%chars() .EQ. "s", "1D monomials: varname 1")
  CALL OK(varname(2)%chars() .EQ. "t", "1D monomials: varname 2")
END BLOCK

! Test 3: two equal monomials have the same uid
BLOCK
  TYPE(Monomial2D_) :: a, b
  INTEGER(I4B) :: uidA, uidB
  CALL a%Initiate(n1=1, n2=2, varname1="x", varname2="y")
  CALL b%Initiate(n1=1, n2=2, varname1="x", varname2="y")
  uidA = a%uid
  uidB = b%uid
  CALL OK(uidA .EQ. uidB, "equal monomials: same uid")
END BLOCK

END PROGRAM main
