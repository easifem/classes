!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: Initiate a 2D Lagrange polynomial from a Vandermonde matrix
!
! obj%Initiate2(i, v, order, varname1, varname2, elemType, isVandermonde)
! sets obj to the i-th Lagrange polynomial. v is the Vandermonde matrix
! of the points and does not change. On the triangle (0,0), (1,0), (0,1)
! of order 1 the polynomials are 1 - x - y, x and y.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Triangle
USE Lagrange2D_Class, ONLY: Lagrange2D_
USE LagrangePolynomialUtility, ONLY: LagrangeVandermonde
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP) :: xij(2, 3)
REAL(DFP), ALLOCATABLE :: v(:, :), v0(:, :)
TYPE(Lagrange2D_) :: obj

CALL e%SetQuietMode(math%yes)

xij = RESHAPE([0.0_DFP, 0.0_DFP, 1.0_DFP, 0.0_DFP, 0.0_DFP, 1.0_DFP], &
              [2, 3])
v = LagrangeVandermonde(xij=xij, order=1_I4B, elemType=Triangle)
v0 = v

! Test 1: the first polynomial is 1 - x - y
BLOCK
  CALL obj%Initiate2(i=1_I4B, v=v, order=1_I4B, varname1="x", &
                     varname2="y", elemType=Triangle, &
                     isVandermonde=.TRUE.)
  CALL OK(ABS(obj%EvalScalar(0.2_DFP, 0.3_DFP) - 0.5_DFP) .LT. tol, &
          "L1(0.2, 0.3) = 0.5")
  CALL OK(ALL(ABS(v - v0) .LT. tol), "v does not change")
END BLOCK

! Test 2: the same matrix gives the third polynomial, L3 = y
BLOCK
  CALL obj%Initiate2(i=3_I4B, v=v, order=1_I4B, varname1="x", &
                     varname2="y", elemType=Triangle, &
                     isVandermonde=.TRUE.)
  CALL OK(ABS(obj%EvalScalar(0.2_DFP, 0.3_DFP) - 0.3_DFP) .LT. tol, &
          "L3(0.2, 0.3) = 0.3")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
