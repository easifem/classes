!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Construct one 1D Lagrange polynomial with Lagrange1D
!
! The function Lagrange1D returns the i-th Lagrange polynomial. It
! takes the points x, the Vandermonde matrix v, or the LU factors of v
! with ipiv. All three forms give the same polynomial.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GE_LUMethods, ONLY: GetLU
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE InterpolationUtility, ONLY: VandermondeMatrix
USE Lagrange1D_Class, ONLY: Lagrange1D
USE Lagrange1D_Class, ONLY: Lagrange1D_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), PARAMETER :: x(3) = [-1.0_DFP, 0.0_DFP, 1.0_DFP]
TYPE(Lagrange1D_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: Lagrange1D(i, x, order, varname) gives 0.5 x^2 + 0.5 x
BLOCK
  obj = Lagrange1D(i=3_I4B, x=x, order=2_I4B, varname="x")
  CALL OK(ABS(obj%EvalScalar(x(3)) - 1.0_DFP) .LT. tol, "L3(x3) = 1")
  CALL OK(ABS(obj%EvalScalar(x(1))) .LT. tol, "L3(x1) = 0")
  CALL OK(ABS(obj%EvalScalar(x(2))) .LT. tol, "L3(x2) = 0")
  CALL OK(ALL(ABS(obj%GetCoeff() - [0.0_DFP, 0.5_DFP, 0.5_DFP]) &
              .LT. tol), "coefficients are 0, 0.5, 0.5")
  CALL OK(obj%varname%chars() .EQ. "x", "varname is x")
END BLOCK

! Test 2: Lagrange1D(i, v, order, varname) from the Vandermonde matrix
BLOCK
  REAL(DFP) :: v(3, 3)
  TYPE(Lagrange1D_) :: obj2

  v = VandermondeMatrix(order=2_I4B, x=x)
  obj2 = Lagrange1D(i=3_I4B, v=v, order=2_I4B, varname="x")
  CALL OK(ALL(ABS(obj2%GetCoeff() - obj%GetCoeff()) .LT. tol), &
          "Vandermonde form gives the same coefficients")
  CALL obj2%DEALLOCATE()
END BLOCK

! Test 3: Lagrange1D(i, v, order, ipiv, varname) from the LU factors
BLOCK
  REAL(DFP) :: v(3, 3)
  INTEGER(I4B) :: ipiv(3), info
  TYPE(Lagrange1D_) :: obj3

  v = VandermondeMatrix(order=2_I4B, x=x)
  CALL GetLU(A=v, IPIV=ipiv, info=info)
  obj3 = Lagrange1D(i=3_I4B, v=v, order=2_I4B, ipiv=ipiv, varname="x")
  CALL OK(ALL(ABS(obj3%GetCoeff() - obj%GetCoeff()) .LT. tol), &
          "LU form gives the same coefficients")
  CALL obj3%DEALLOCATE()
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
