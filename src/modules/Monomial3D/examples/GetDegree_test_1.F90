!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Get the powers and the coefficient of a 3D monomial
!
! GetDegree returns the powers [n1, n2, n3]. GetCoeff returns 1: a
! monomial has no coefficient.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Monomial3D_Class, ONLY: Monomial3D
USE Monomial3D_Class, ONLY: Monomial3D_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(Monomial3D_) :: obj

CALL e%SetQuietMode(math%yes)

obj = Monomial3D(n1=4, n2=0, n3=1, varname1="x", varname2="y", &
                 varname3="z")

! Test 1: GetDegree returns the three powers
BLOCK
  INTEGER(I4B) :: degree(3)
  degree = obj%GetDegree()
  CALL OK(ALL(degree .EQ. [4, 0, 1]), "degree [4, 0, 1]")
  CALL OK(SUM(degree) .EQ. 5, "total degree 5")
END BLOCK

! Test 2: GetCoeff is always 1
BLOCK
  CALL OK(ABS(obj%GetCoeff() - 1.0_DFP) .LT. 1.0E-14_DFP, "coeff is 1")
END BLOCK

END PROGRAM main
