!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Initiate a 3D monomial from powers or from 1D monomials
!
! Initiate(n1, n2, n3, varname1, varname2, varname3) sets the powers
! and the variable names of x^n1 y^n2 z^n3.
! Initiate(f1, f2, f3) takes the powers and names from three
! Monomial1D_ objects.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE Monomial1D_Class, ONLY: Monomial1D
USE Monomial1D_Class, ONLY: Monomial1D_
USE Monomial3D_Class, ONLY: Monomial3D_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: Initiate from powers and names
BLOCK
  TYPE(Monomial3D_) :: obj
  TYPE(String) :: varname(3)
  CALL obj%Initiate(n1=1, n2=2, n3=3, varname1="x", varname2="y", &
                    varname3="z")
  varname = obj%GetVarname()
  CALL OK(ALL(obj%GetDegree() .EQ. [1, 2, 3]), "powers: degree")
  CALL OK(varname(1) .EQ. "x", "powers: varname 1")
  CALL OK(varname(2) .EQ. "y", "powers: varname 2")
  CALL OK(varname(3) .EQ. "z", "powers: varname 3")
END BLOCK

! Test 2: Initiate from three 1D monomials
BLOCK
  TYPE(Monomial3D_) :: obj
  TYPE(Monomial1D_) :: f1, f2, f3
  TYPE(String) :: varname(3)
  f1 = Monomial1D(degree=2, varname="s")
  f2 = Monomial1D(degree=0, varname="t")
  f3 = Monomial1D(degree=4, varname="u")
  CALL obj%Initiate(f1=f1, f2=f2, f3=f3)
  varname = obj%GetVarname()
  CALL OK(ALL(obj%GetDegree() .EQ. [2, 0, 4]), "1D: degree")
  CALL OK(varname(1) .EQ. "s", "1D: varname 1")
  CALL OK(varname(3) .EQ. "u", "1D: varname 3")
END BLOCK

! Test 3: both forms give the same uid for the same monomial
BLOCK
  TYPE(Monomial3D_) :: a, b
  CALL a%Initiate(n1=1, n2=0, n3=2, varname1="x", varname2="y", &
                  varname3="z")
  CALL b%Initiate(f1=Monomial1D(degree=1, varname="x"), &
                  f2=Monomial1D(degree=0, varname="y"), &
                  f3=Monomial1D(degree=2, varname="z"))
  CALL OK(a%uid .EQ. b%uid, "same monomial: same uid")
END BLOCK

END PROGRAM main
