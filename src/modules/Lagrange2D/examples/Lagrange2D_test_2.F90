!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Construct all 2D Lagrange polynomials of an element
!
! Lagrange2D(xij, order, varname1, varname2, elemType) returns one
! Lagrange polynomial per point. Entry i is 1 at point i and 0 at the
! other points. The polynomials sum to 1 everywhere.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Triangle
USE Lagrange2D_Class, ONLY: Lagrange2D
USE Lagrange2D_Class, ONLY: Lagrange2D_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP) :: xij(2, 6)
TYPE(Lagrange2D_) :: obj(6)

CALL e%SetQuietMode(math%yes)

! order 2 triangle: three vertices, then three edge midpoints
xij = RESHAPE([0.0_DFP, 0.0_DFP, 1.0_DFP, 0.0_DFP, 0.0_DFP, 1.0_DFP, &
               0.5_DFP, 0.0_DFP, 0.5_DFP, 0.5_DFP, 0.0_DFP, 0.5_DFP], &
              [2, 6])

obj = Lagrange2D(xij=xij, order=2_I4B, varname1="x", varname2="y", &
                 elemType=Triangle)

! Test 1: Li(xj) = delta_ij
BLOCK
  INTEGER(I4B) :: ii, jj
  REAL(DFP) :: val
  LOGICAL :: isok

  isok = .TRUE.
  DO ii = 1, 6
    DO jj = 1, 6
      val = obj(ii)%EvalScalar(xij(1, jj), xij(2, jj))
      IF (ii .EQ. jj) THEN
        isok = isok .AND. ABS(val - 1.0_DFP) .LT. tol
      ELSE
        isok = isok .AND. ABS(val) .LT. tol
      END IF
    END DO
  END DO
  CALL OK(isok, "Li(xj) = delta_ij")
END BLOCK

! Test 2: the polynomials sum to 1 inside the triangle
BLOCK
  REAL(DFP) :: s
  INTEGER(I4B) :: ii

  s = 0.0_DFP
  DO ii = 1, 6
    s = s + obj(ii)%EvalScalar(0.2_DFP, 0.3_DFP)
  END DO
  CALL OK(ABS(s - 1.0_DFP) .LT. tol, "sum of Li(0.2, 0.3) is 1")
END BLOCK

! Test 3: entry 4 equals the single polynomial Lagrange2D(i=4, ...)
BLOCK
  TYPE(Lagrange2D_) :: one

  one = Lagrange2D(i=4_I4B, xij=xij, order=2_I4B, varname1="x", &
                   varname2="y", elemType=Triangle)
  CALL OK(ALL(ABS(one%GetCoeff() - obj(4)%GetCoeff()) .LT. tol), &
          "obj(4) equals Lagrange2D(i=4, ...)")
  CALL OK(obj(4)%GetOrder() .EQ. 2_I4B, "order is 2")
  CALL one%DEALLOCATE()
END BLOCK

END PROGRAM main
