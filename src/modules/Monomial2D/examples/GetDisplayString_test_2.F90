!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Readable string of a 2D monomial when the first power is 0
!
! The constant monomial gives "1". A monomial in the second variable
! only, such as y^2, gives "y^2" without a leading space.
!
! A Polynomial2D_ writes its constant term as the coefficient alone.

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

CALL e%SetQuietMode(math%yes)

! Test 1: both powers are 0
BLOCK
  TYPE(Monomial2D_) :: obj
  TYPE(String) :: astr
  CALL obj%Initiate(n1=0, n2=0, varname1="x", varname2="y")
  astr = obj%GetDisplayString()
  CALL OK(astr%chars() .EQ. "1", "constant is 1")
END BLOCK

! Test 2: the first power is 0, no leading space
BLOCK
  TYPE(Monomial2D_) :: obj
  TYPE(String) :: astr
  CALL obj%Initiate(n1=0, n2=2, varname1="x", varname2="y")
  astr = obj%GetDisplayString()
  CALL OK(astr%chars() .EQ. "y^2", "y^2")
  CALL OK(LEN(astr%chars()) .EQ. 3, "y^2: length 3")
END BLOCK

! Test 3: the "1" is not joined to the coefficient of a polynomial.
! The string of 2 x is the string of the constant 2 followed by "x^1".
BLOCK
  TYPE(Polynomial2D_) :: p, q
  TYPE(String) :: constStr, linearStr
  INTEGER(I4B) :: degree(1, 2)
  degree(1, :) = [0, 0]
  CALL p%Initiate(coeff=[2.0_DFP], degree=degree, varname1="x", &
                  varname2="y")
  degree(1, :) = [1, 0]
  CALL q%Initiate(coeff=[2.0_DFP], degree=degree, varname1="x", &
                  varname2="y")
  constStr = p%GetDisplayString()
  linearStr = q%GetDisplayString()
  CALL OK(TRIM(constStr%chars())//"x^1" .EQ. linearStr%chars(), &
          "polynomial: constant term is the coefficient")
END BLOCK

END PROGRAM main
