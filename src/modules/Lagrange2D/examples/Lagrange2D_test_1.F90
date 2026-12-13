!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Construct one 2D Lagrange polynomial with Lagrange2D
!
! The function Lagrange2D returns the i-th Lagrange polynomial of an
! element. It takes the points xij, the Vandermonde matrix v, or the LU
! factors of v with ipiv. All three forms give the same polynomial.
! On the triangle (0,0), (1,0), (0,1) of order 1 the polynomials are
! 1 - x - y, x and y.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GE_LUMethods, ONLY: GetLU
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Quadrangle
USE GlobalData, ONLY: Triangle
USE Lagrange2D_Class, ONLY: Lagrange2D
USE Lagrange2D_Class, ONLY: Lagrange2D_
USE LagrangePolynomialUtility, ONLY: LagrangeVandermonde
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP) :: xij(2, 3)
TYPE(Lagrange2D_) :: obj

CALL e%SetQuietMode(math%yes)

xij = RESHAPE([0.0_DFP, 0.0_DFP, 1.0_DFP, 0.0_DFP, 0.0_DFP, 1.0_DFP], &
              [2, 3])

! Test 1: Lagrange2D(i, xij, ...) on a triangle gives L1 = 1 - x - y
BLOCK
  obj = Lagrange2D(i=1_I4B, xij=xij, order=1_I4B, varname1="x", &
                   varname2="y", elemType=Triangle)
  CALL OK(ABS(obj%EvalScalar(0.0_DFP, 0.0_DFP) - 1.0_DFP) .LT. tol, &
          "L1(0, 0) = 1")
  CALL OK(ABS(obj%EvalScalar(1.0_DFP, 0.0_DFP)) .LT. tol, "L1(1, 0) = 0")
  CALL OK(ABS(obj%EvalScalar(0.0_DFP, 1.0_DFP)) .LT. tol, "L1(0, 1) = 0")
  CALL OK(ABS(obj%EvalScalar(0.25_DFP, 0.25_DFP) - 0.5_DFP) .LT. tol, &
          "L1(0.25, 0.25) = 0.5")
  CALL OK(obj%varname(1)%chars() .EQ. "x", "varname1 is x")
  CALL OK(obj%varname(2)%chars() .EQ. "y", "varname2 is y")
END BLOCK

! Test 2: Lagrange2D(i, v, ..., isVandermonde) gives the same result
BLOCK
  REAL(DFP), ALLOCATABLE :: v(:, :)
  TYPE(Lagrange2D_) :: obj2

  v = LagrangeVandermonde(xij=xij, order=1_I4B, elemType=Triangle)
  obj2 = Lagrange2D(i=1_I4B, v=v, order=1_I4B, varname1="x", &
                    varname2="y", elemType=Triangle, isVandermonde=.TRUE.)
  CALL OK(ALL(ABS(obj2%GetCoeff() - obj%GetCoeff()) .LT. tol), &
          "Vandermonde form gives the same coefficients")
  CALL obj2%DEALLOCATE()
END BLOCK

! Test 3: Lagrange2D(i, v, order, ipiv, ...) from LU factors
BLOCK
  REAL(DFP), ALLOCATABLE :: v(:, :)
  INTEGER(I4B) :: ipiv(3), info
  TYPE(Lagrange2D_) :: obj3

  v = LagrangeVandermonde(xij=xij, order=1_I4B, elemType=Triangle)
  CALL GetLU(A=v, IPIV=ipiv, info=info)
  obj3 = Lagrange2D(i=1_I4B, v=v, order=1_I4B, ipiv=ipiv, &
                    varname1="x", varname2="y", elemType=Triangle)
  CALL OK(ALL(ABS(obj3%GetCoeff() - obj%GetCoeff()) .LT. tol), &
          "LU form gives the same coefficients")
  CALL obj3%DEALLOCATE()
END BLOCK

! Test 4: bilinear polynomial on the quadrangle [-1, 1]^2
BLOCK
  REAL(DFP) :: qij(2, 4)
  TYPE(Lagrange2D_) :: q

  qij = RESHAPE([-1.0_DFP, -1.0_DFP, 1.0_DFP, -1.0_DFP, &
                 1.0_DFP, 1.0_DFP, -1.0_DFP, 1.0_DFP], [2, 4])
  q = Lagrange2D(i=3_I4B, xij=qij, order=1_I4B, varname1="x", &
                 varname2="y", elemType=Quadrangle)
  CALL OK(ABS(q%EvalScalar(1.0_DFP, 1.0_DFP) - 1.0_DFP) .LT. tol, &
          "quadrangle: L3(1, 1) = 1")
  CALL OK(ABS(q%EvalScalar(-1.0_DFP, 1.0_DFP)) .LT. tol, &
          "quadrangle: L3(-1, 1) = 0")
  CALL OK(ABS(q%EvalScalar(0.0_DFP, 0.0_DFP) - 0.25_DFP) .LT. tol, &
          "quadrangle: L3(0, 0) = 0.25")
  CALL q%DEALLOCATE()
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
