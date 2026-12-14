!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Get a readable string of a 3D polynomial
!
! GetDisplayString writes each term as its coefficient followed by
! its monomial. Terms with a coefficient near zero are left out.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Polynomial3D_Class, ONLY: Polynomial3D
USE Polynomial3D_Class, ONLY: Polynomial3D_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(Polynomial3D_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: the string names the variables of the terms
BLOCK
  INTEGER(I4B) :: degree(2, 3)
  TYPE(String) :: astr
  degree(1, :) = [2, 0, 0]
  degree(2, :) = [0, 0, 1]
  obj = Polynomial3D(coeff=[3.0_DFP, -1.0_DFP], degree=degree, &
                     varname1="x", varname2="y", varname3="z")
  astr = obj%GetDisplayString()
  CALL OK(INDEX(astr%chars(), "x^2") .GT. 0, "contains x^2")
  CALL OK(INDEX(astr%chars(), "z^1") .GT. 0, "contains z^1")
  CALL OK(INDEX(astr%chars(), "y^") .EQ. 0, "no y term")
END BLOCK

! Test 2: a term with a zero coefficient is left out
BLOCK
  INTEGER(I4B) :: degree(2, 3)
  TYPE(String) :: astr
  degree(1, :) = [2, 0, 0]
  degree(2, :) = [0, 3, 0]
  obj = Polynomial3D(coeff=[3.0_DFP, 0.0_DFP], degree=degree, &
                     varname1="x", varname2="y", varname3="z")
  astr = obj%GetDisplayString()
  CALL OK(INDEX(astr%chars(), "y^3") .EQ. 0, "zero term left out")
END BLOCK

! Test 3: an empty polynomial gives an empty string
BLOCK
  TYPE(Polynomial3D_) :: empty
  TYPE(String) :: astr
  astr = empty%GetDisplayString()
  CALL OK(LEN_TRIM(astr%chars()) .EQ. 0, "empty polynomial")
END BLOCK

CALL obj%DEALLOCATE()

END PROGRAM main
