!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Evaluate all basis polynomials of order 0 to n
!
! BasisEval returns P_0, P_1, ..., P_n. The scalar version takes one
! point and returns n+1 values. The vector version takes several points
! and returns a matrix: ans(i, j) = P_{j-1}(x(i)).
!
! BasisEval uses the coeff and scale arrays passed to it, not the
! values stored in the tree. Here they are the same arrays as those
! given to Initiate (monic Legendre polynomials).
!
! AbstractOrthopol1D_ is abstract, so the test uses the child Jacobi1D_.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Jacobi1D_Class, ONLY: Jacobi1D_
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: n = 3
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(Jacobi1D_) :: obj
REAL(DFP) :: cf(0:n - 1, 2), sc(0:n - 1, 2)
INTEGER(I4B) :: k

CALL e%SetQuietMode(math%yes)

cf(:, 1) = 0.0_DFP
cf(0, 2) = 2.0_DFP
DO k = 1, n - 1
  cf(k, 2) = REAL(k * k, DFP) / REAL(4 * k * k - 1, DFP)
END DO
sc = 1.0_DFP

CALL obj%Initiate(varname="x", n=n, coeff=cf, scale=sc)

! Test 1: scalar version at one point
BLOCK
  REAL(DFP) :: x, ans(n + 1), expected(n + 1)

  x = 0.4_DFP
  ans = obj%BasisEval(x=x, coeff=cf, scale=sc)
  expected = [1.0_DFP, x, x**2 - 1.0_DFP / 3.0_DFP, x**3 - 0.6_DFP * x]
  CALL OK(SIZE(ans) .EQ. n + 1, "scalar BasisEval returns n+1 values")
  CALL OK(ALL(ABS(ans - expected) .LT. tol), &
          "scalar BasisEval gives P_0 to P_3")
END BLOCK

! Test 2: vector version at several points
BLOCK
  REAL(DFP) :: x(4)
  REAL(DFP), ALLOCATABLE :: ans(:, :)
  INTEGER(I4B) :: ii

  x = [-1.0_DFP, -0.2_DFP, 0.5_DFP, 1.0_DFP]
  ans = obj%BasisEval(x=x, coeff=cf, scale=sc)
  CALL OK(SIZE(ans, 1) .EQ. SIZE(x), "rows of BasisEval = size(x)")
  CALL OK(SIZE(ans, 2) .EQ. n + 1, "columns of BasisEval = n+1")

  CALL OK(ALL(ABS(ans(:, 1) - 1.0_DFP) .LT. tol), "column 1 is P_0")
  CALL OK(ALL(ABS(ans(:, 2) - x) .LT. tol), "column 2 is P_1")
  CALL OK(ALL(ABS(ans(:, 3) - (x**2 - 1.0_DFP / 3.0_DFP)) .LT. tol), &
          "column 3 is P_2")
  CALL OK(ALL(ABS(ans(:, 4) - (x**3 - 0.6_DFP * x)) .LT. tol), &
          "column 4 is P_3")

  ! row i agrees with the scalar version at x(i)
  DO ii = 1, SIZE(x)
    CALL OK(ALL(ABS(ans(ii, :) - obj%BasisEval(x=x(ii), coeff=cf, &
                                               scale=sc)) .LT. tol), &
            "row of vector BasisEval equals scalar BasisEval")
  END DO
END BLOCK

! Test 3: last column agrees with Eval of the tree
BLOCK
  REAL(DFP) :: x, ans(n + 1)

  x = -0.65_DFP
  ans = obj%BasisEval(x=x, coeff=cf, scale=sc)
  CALL OK(ABS(ans(n + 1) - obj%Eval(x)) .LT. tol, &
          "BasisEval(n+1) equals Eval")
END BLOCK

CALL obj%DEALLOCATE()

END PROGRAM main
