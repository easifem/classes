!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Total order of a 2D polynomial
!
! GetOrder returns the largest total power of the terms:
!
!   order = MAX_i (degree(i, 1) + degree(i, 2))
!
! An empty polynomial has order 0.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Polynomial2D_Class, ONLY: Polynomial2D_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: p = 1 + x^4 + x^2 y^3 has order 5
BLOCK
  TYPE(Polynomial2D_) :: obj
  INTEGER(I4B) :: degree(3, 2)
  degree(:, 1) = [0, 4, 2]
  degree(:, 2) = [0, 0, 3]
  CALL obj%Initiate(coeff=[1.0_DFP, 1.0_DFP, 1.0_DFP], degree=degree, &
                    varname1="x", varname2="y")
  CALL OK(obj%GetOrder() .EQ. 5, "order 5")
END BLOCK

! Test 2: a constant has order 0
BLOCK
  TYPE(Polynomial2D_) :: obj
  INTEGER(I4B) :: degree(1, 2)
  degree = 0
  CALL obj%Initiate(coeff=[7.0_DFP], degree=degree, &
                    varname1="x", varname2="y")
  CALL OK(obj%GetOrder() .EQ. 0, "constant")
END BLOCK

! Test 3: empty polynomial
BLOCK
  TYPE(Polynomial2D_) :: obj
  CALL OK(obj%GetOrder() .EQ. 0, "empty")
END BLOCK

END PROGRAM main
