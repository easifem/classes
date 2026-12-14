!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Initiate a 1D Lagrange polynomial from LU factors
!
! obj%Initiate(i, v, ipiv, varname) makes the i-th Lagrange polynomial
! from the LU factors of the Vandermonde matrix. Get v and ipiv with
! GetLU. One factorization serves all polynomials of the points.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GE_LUMethods, ONLY: GetLU
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE InterpolationUtility, ONLY: VandermondeMatrix
USE Lagrange1D_Class, ONLY: Lagrange1D_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), PARAMETER :: x(4) = [0.0_DFP, 1.0_DFP, 2.0_DFP, 3.0_DFP]
REAL(DFP) :: v(4, 4)
INTEGER(I4B) :: ipiv(4), info
TYPE(Lagrange1D_) :: obj

CALL e%SetQuietMode(math%yes)

v = VandermondeMatrix(order=3_I4B, x=x)
CALL GetLU(A=v, IPIV=ipiv, info=info)

! Test 1: the LU factorization succeeds
CALL OK(info .EQ. 0, "GetLU gives info = 0")

! Test 2: each polynomial is 1 at its own point and 0 at the others
BLOCK
  INTEGER(I4B) :: ii, jj
  LOGICAL :: isok

  isok = .TRUE.
  DO ii = 1, 4
    CALL obj%Initiate(i=ii, v=v, ipiv=ipiv, varname="x")
    DO jj = 1, 4
      IF (ii .EQ. jj) THEN
        isok = isok .AND. ABS(obj%EvalScalar(x(jj)) - 1.0_DFP) .LT. tol
      ELSE
        isok = isok .AND. ABS(obj%EvalScalar(x(jj))) .LT. tol
      END IF
    END DO
  END DO
  CALL OK(isok, "Li(xj) = delta_ij")
END BLOCK

! Test 3: the result equals the polynomial made from the points
BLOCK
  TYPE(Lagrange1D_) :: ref

  CALL obj%Initiate(i=2_I4B, v=v, ipiv=ipiv, varname="x")
  CALL ref%Initiate(i=2_I4B, x=x, varname="x")
  CALL OK(ALL(ABS(obj%GetCoeff() - ref%GetCoeff()) .LT. tol), &
          "same coefficients as Initiate(i, x, varname)")
  CALL OK(obj%GetOrder() .EQ. 3_I4B, "order is 3")
  CALL ref%DEALLOCATE()
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
