!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Even 1D monomials up to an order
!
! EvenMonomials1D(order, varname) returns x^0, x^2, x^4, ... up to the
! largest even degree not above order. The result has order/2 + 1
! entries.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE Monomial1D_Class, ONLY: EvenMonomials1D
USE Monomial1D_Class, ONLY: Monomial1D_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: order 4 gives x^0, x^2, x^4
BLOCK
  TYPE(Monomial1D_), ALLOCATABLE :: ans(:)
  INTEGER(I4B) :: ii

  ans = EvenMonomials1D(order=4_I4B, varname="x")
  CALL OK(SIZE(ans) .EQ. 3_I4B, "order 4: 3 monomials")
  CALL OK(ALL([(ans(ii)%GetDegree(), ii=1, 3)] .EQ. [0, 2, 4]), &
          "order 4: degrees 0, 2, 4")
END BLOCK

! Test 2: odd order 5 gives the same as order 4
BLOCK
  TYPE(Monomial1D_), ALLOCATABLE :: ans(:)
  INTEGER(I4B) :: ii

  ans = EvenMonomials1D(order=5_I4B, varname="x")
  CALL OK(SIZE(ans) .EQ. 3_I4B, "order 5: 3 monomials")
  CALL OK(ALL([(ans(ii)%GetDegree(), ii=1, 3)] .EQ. [0, 2, 4]), &
          "order 5: degrees 0, 2, 4")
END BLOCK

! Test 3: order 0 gives only x^0
BLOCK
  TYPE(Monomial1D_), ALLOCATABLE :: ans(:)

  ans = EvenMonomials1D(order=0_I4B, varname="x")
  CALL OK(SIZE(ans) .EQ. 1_I4B, "order 0: 1 monomial")
END BLOCK

END PROGRAM main
