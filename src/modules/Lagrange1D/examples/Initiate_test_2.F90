!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Initiate a 1D Lagrange polynomial from a Vandermonde matrix
!
! obj%Initiate(i, v, varname) makes the i-th Lagrange polynomial from
! the Vandermonde matrix v of the points, v(j, k) = x(j)**(k-1).
! The order is SIZE(v, 1) - 1. The result equals the polynomial made
! from the points.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE InterpolationUtility, ONLY: VandermondeMatrix
USE Lagrange1D_Class, ONLY: Lagrange1D_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), PARAMETER :: x(3) = [-1.0_DFP, 0.0_DFP, 1.0_DFP]
REAL(DFP) :: v(3, 3)
TYPE(Lagrange1D_) :: obj

CALL e%SetQuietMode(math%yes)

v = VandermondeMatrix(order=2_I4B, x=x)

! Test 1: each polynomial is 1 at its own point and 0 at the others
BLOCK
  INTEGER(I4B) :: ii, jj
  LOGICAL :: isok

  isok = .TRUE.
  DO ii = 1, 3
    CALL obj%Initiate(i=ii, v=v, varname="x")
    DO jj = 1, 3
      IF (ii .EQ. jj) THEN
        isok = isok .AND. ABS(obj%EvalScalar(x(jj)) - 1.0_DFP) .LT. tol
      ELSE
        isok = isok .AND. ABS(obj%EvalScalar(x(jj))) .LT. tol
      END IF
    END DO
  END DO
  CALL OK(isok, "Li(xj) = delta_ij")
END BLOCK

! Test 2: the result equals the polynomial made from the points
BLOCK
  TYPE(Lagrange1D_) :: ref

  CALL obj%Initiate(i=3_I4B, v=v, varname="x")
  CALL ref%Initiate(i=3_I4B, x=x, varname="x")
  CALL OK(ALL(ABS(obj%GetCoeff() - ref%GetCoeff()) .LT. tol), &
          "same coefficients as Initiate(i, x, varname)")
  CALL OK(ALL(obj%GetDegree() .EQ. ref%GetDegree()), &
          "same degrees as Initiate(i, x, varname)")
  CALL ref%DEALLOCATE()
END BLOCK

! Test 3: Initiate does not change v
BLOCK
  CALL OK(ALL(ABS(v - VandermondeMatrix(order=2_I4B, x=x)) .LT. tol), &
          "v is unchanged")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
