!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Odd 1D monomials up to an order
!
! OddMonomials1D(order, varname) returns x^1, x^3, x^5, ... up to the
! largest odd degree not above order. The result has (order + 1)/2
! entries, so order 0 gives an empty array.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE Monomial1D_Class, ONLY: Monomial1D_
USE Monomial1D_Class, ONLY: OddMonomials1D
USE Test_Method, ONLY: OK
IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: order 5 gives x^1, x^3, x^5
BLOCK
  TYPE(Monomial1D_), ALLOCATABLE :: ans(:)
  INTEGER(I4B) :: ii

  ans = OddMonomials1D(order=5_I4B, varname="x")
  CALL OK(SIZE(ans) .EQ. 3_I4B, "order 5: 3 monomials")
  CALL OK(ALL([(ans(ii)%GetDegree(), ii=1, 3)] .EQ. [1, 3, 5]), &
          "order 5: degrees 1, 3, 5")
END BLOCK

! Test 2: even order 4 gives x^1, x^3
BLOCK
  TYPE(Monomial1D_), ALLOCATABLE :: ans(:)
  INTEGER(I4B) :: ii

  ans = OddMonomials1D(order=4_I4B, varname="x")
  CALL OK(SIZE(ans) .EQ. 2_I4B, "order 4: 2 monomials")
  CALL OK(ALL([(ans(ii)%GetDegree(), ii=1, 2)] .EQ. [1, 3]), &
          "order 4: degrees 1, 3")
END BLOCK

! Test 3: order 0 gives no monomial
BLOCK
  TYPE(Monomial1D_), ALLOCATABLE :: ans(:)

  ans = OddMonomials1D(order=0_I4B, varname="x")
  CALL OK(SIZE(ans) .EQ. 0_I4B, "order 0: empty")
END BLOCK

END PROGRAM main
