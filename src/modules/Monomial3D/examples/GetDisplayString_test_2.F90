!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Display string of a 3D monomial when leading powers are zero
!
! The string never starts with a blank. The constant monomial gives
! "1". A constant term of a polynomial shows only its coefficient.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Monomial3D_Class, ONLY: Monomial3D
USE Monomial3D_Class, ONLY: Monomial3D_
USE Polynomial3D_Class, ONLY: Polynomial3D
USE Polynomial3D_Class, ONLY: Polynomial3D_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: no leading blank when the first powers are zero
! The lengths are compared too: Fortran ignores trailing blanks
BLOCK
  TYPE(Monomial3D_) :: obj
  TYPE(String) :: astr
  obj = Monomial3D(n1=0, n2=2, n3=0, varname1="x", varname2="y", &
                   varname3="z")
  astr = obj%GetDisplayString()
  CALL OK(astr%chars() .EQ. "y^2", "y^2")
  CALL OK(LEN(astr%chars()) .EQ. 3, "y^2 has length 3")

  obj = Monomial3D(n1=0, n2=0, n3=3, varname1="x", varname2="y", &
                   varname3="z")
  astr = obj%GetDisplayString()
  CALL OK(astr%chars() .EQ. "z^3", "z^3")

  obj = Monomial3D(n1=0, n2=2, n3=3, varname1="x", varname2="y", &
                   varname3="z")
  astr = obj%GetDisplayString()
  CALL OK(astr%chars() .EQ. "y^2 z^3", "y^2 z^3")
END BLOCK

! Test 2: the constant monomial is "1"
BLOCK
  TYPE(Monomial3D_) :: obj
  TYPE(String) :: astr
  obj = Monomial3D(n1=0, n2=0, n3=0, varname1="x", varname2="y", &
                   varname3="z")
  astr = obj%GetDisplayString()
  CALL OK(astr%chars() .EQ. "1", "constant monomial is 1")
END BLOCK

! Test 3: the "1" is not written after the coefficient of a polynomial
! The string of 5 x is the string of 5 followed by x^1
BLOCK
  TYPE(Polynomial3D_) :: poly
  TYPE(String) :: constStr, linearStr
  INTEGER(I4B) :: degree(1, 3)
  degree(1, :) = [0, 0, 0]
  poly = Polynomial3D(coeff=[5.0_DFP], degree=degree, varname1="x", &
                      varname2="y", varname3="z")
  constStr = poly%GetDisplayString()
  degree(1, :) = [1, 0, 0]
  poly = Polynomial3D(coeff=[5.0_DFP], degree=degree, varname1="x", &
                      varname2="y", varname3="z")
  linearStr = poly%GetDisplayString()
  CALL OK(constStr%chars()//"x^1" .EQ. linearStr%chars(), &
          "constant term shows only its coefficient")
  CALL poly%DEALLOCATE()
END BLOCK

END PROGRAM main
