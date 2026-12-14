!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Degrees of the monomials of a 1D polynomial
!
! GetDegree returns the degrees in increasing order. An empty
! polynomial returns an array of size zero.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Polynomial1D_Class, ONLY: Polynomial1D
USE Polynomial1D_Class, ONLY: Polynomial1D_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: p = 2x^4 + x gives [1, 4]
BLOCK
  TYPE(Polynomial1D_) :: p
  INTEGER(I4B), ALLOCATABLE :: degree(:)

  p = Polynomial1D(coeff=[2.0_DFP, 1.0_DFP], degree=[4_I4B, 1_I4B], &
                   varname="x")
  degree = p%GetDegree()
  CALL OK(SIZE(degree) .EQ. 2_I4B, "two degrees")
  CALL OK(ALL(degree .EQ. [1_I4B, 4_I4B]), "degrees are [1, 4]")
END BLOCK

! Test 2: an empty polynomial gives size zero
BLOCK
  TYPE(Polynomial1D_) :: p

  CALL OK(SIZE(p%GetDegree()) .EQ. 0_I4B, "empty polynomial")
END BLOCK

END PROGRAM main
