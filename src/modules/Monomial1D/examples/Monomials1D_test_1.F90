!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: All 1D monomials up to an order
!
! Monomials1D(order, varname) returns x^0, x^1, ..., x^order, so the
! result has order + 1 entries.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE Monomial1D_Class, ONLY: Monomial1D_
USE Monomial1D_Class, ONLY: Monomials1D
USE Test_Method, ONLY: OK
IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: order 3 gives x^0, x^1, x^2, x^3
BLOCK
  TYPE(Monomial1D_), ALLOCATABLE :: ans(:)
  INTEGER(I4B) :: ii

  ans = Monomials1D(order=3_I4B, varname="x")
  CALL OK(SIZE(ans) .EQ. 4_I4B, "4 monomials")
  CALL OK(ALL([(ans(ii)%GetDegree(), ii=1, 4)] .EQ. [0, 1, 2, 3]), &
          "degrees 0 to 3")
  CALL OK(ans(4)%varname%chars() .EQ. "x", "varname is x")
END BLOCK

! Test 2: order 0 gives only x^0
BLOCK
  TYPE(Monomial1D_), ALLOCATABLE :: ans(:)

  ans = Monomials1D(order=0_I4B, varname="x")
  CALL OK(SIZE(ans) .EQ. 1_I4B, "1 monomial")
  CALL OK(ans(1)%GetDegree() .EQ. 0_I4B, "degree 0")
END BLOCK

END PROGRAM main
