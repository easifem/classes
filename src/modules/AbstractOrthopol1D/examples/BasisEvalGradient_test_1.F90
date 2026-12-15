!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Evaluate the gradient of all basis polynomials of order 0 to n
!
! BasisEvalGradient returns P_0', P_1', ..., P_n'. The scalar version
! takes one point and returns n+1 values. The vector version takes
! several points and returns a matrix: ans(i, j) = P_{j-1}'(x(i)).
!
! AbstractOrthopol1D_ is abstract. The test uses the child
! ChebyshevFirst1D_, because it inherits BasisEvalGradient.
!
! T_0' = 0, T_1' = 1, T_2' = 4x, T_3' = 12x^2 - 3

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ChebyshevFirst1D_Class, ONLY: ChebyshevFirst1D_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: n = 3
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(ChebyshevFirst1D_) :: obj
REAL(DFP) :: cf(0:n - 1, 2), sc(0:n - 1, 2)

CALL e%SetQuietMode(math%yes)

CALL obj%GetCoeffScale(n=n, coeff=cf, scale=sc)
CALL obj%Initiate(varname="x", n=n, coeff=cf, scale=sc)

! Test 1: scalar version at one point
BLOCK
  REAL(DFP) :: x
  REAL(DFP), ALLOCATABLE :: ans(:)

  x = 0.4_DFP
  ans = obj%BasisEvalGradient(x=x, coeff=cf, scale=sc)
  CALL OK(SIZE(ans) .EQ. n + 1, "scalar version returns n+1 values")
  CALL OK(ALL(ABS(ans - [0.0_DFP, 1.0_DFP, 4.0_DFP * x, &
                         12.0_DFP * x**2 - 3.0_DFP]) .LT. tol), &
          "scalar version gives T_0' to T_3'")
  CALL OK(ABS(ans(n + 1) - obj%EvalGradient(x)) .LT. tol, &
          "last value equals EvalGradient")
END BLOCK

! Test 2: vector version at several points, end points included
BLOCK
  REAL(DFP) :: x(4)
  REAL(DFP), ALLOCATABLE :: ans(:, :)

  x = [-1.0_DFP, -0.2_DFP, 0.5_DFP, 1.0_DFP]
  ans = obj%BasisEvalGradient(x=x, coeff=cf, scale=sc)
  CALL OK(SIZE(ans, 1) .EQ. SIZE(x), "rows of the result = size(x)")
  CALL OK(SIZE(ans, 2) .EQ. n + 1, "columns of the result = n+1")
  CALL OK(ALL(ABS(ans(:, 1)) .LT. tol), "column 1 is T_0'")
  CALL OK(ALL(ABS(ans(:, 2) - 1.0_DFP) .LT. tol), "column 2 is T_1'")
  CALL OK(ALL(ABS(ans(:, 3) - 4.0_DFP * x) .LT. tol), &
          "column 3 is T_2'")
  CALL OK(ALL(ABS(ans(:, 4) - (12.0_DFP * x**2 - 3.0_DFP)) .LT. tol), &
          "column 4 is T_3'")
END BLOCK

! Test 3: order 0 gives only T_0' = 0
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:)

  CALL obj%Initiate(varname="x", n=0_I4B, coeff=cf, scale=sc)
  ans = obj%BasisEvalGradient(x=0.4_DFP, coeff=cf, scale=sc)
  CALL OK(SIZE(ans) .EQ. 1, "order 0 returns one value")
  CALL OK(ABS(ans(1)) .LT. tol, "order 0 gives T_0' = 0")
END BLOCK

CALL obj%DEALLOCATE()

END PROGRAM main
