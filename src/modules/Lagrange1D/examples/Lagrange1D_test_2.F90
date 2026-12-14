!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Construct all 1D Lagrange polynomials of a point set
!
! Lagrange1D(x, order, varname) returns one Lagrange polynomial per
! point. Entry i is 1 at x(i) and 0 at the other points. The
! polynomials sum to 1 everywhere (partition of unity).

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Lagrange1D_Class, ONLY: Lagrange1D
USE Lagrange1D_Class, ONLY: Lagrange1D_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), PARAMETER :: x(4) = [-1.0_DFP, -0.5_DFP, 0.5_DFP, 1.0_DFP]
TYPE(Lagrange1D_) :: obj(4)

CALL e%SetQuietMode(math%yes)

obj = Lagrange1D(x=x, order=3_I4B, varname="x")

! Test 1: Li(xj) = delta_ij
BLOCK
  INTEGER(I4B) :: ii, jj
  LOGICAL :: isok

  isok = .TRUE.
  DO ii = 1, 4
    DO jj = 1, 4
      IF (ii .EQ. jj) THEN
        isok = isok .AND. &
               ABS(obj(ii)%EvalScalar(x(jj)) - 1.0_DFP) .LT. tol
      ELSE
        isok = isok .AND. ABS(obj(ii)%EvalScalar(x(jj))) .LT. tol
      END IF
    END DO
  END DO
  CALL OK(isok, "Li(xj) = delta_ij")
END BLOCK

! Test 2: the polynomials sum to 1 at a point between the nodes
BLOCK
  REAL(DFP) :: s
  INTEGER(I4B) :: ii

  s = 0.0_DFP
  DO ii = 1, 4
    s = s + obj(ii)%EvalScalar(0.3_DFP)
  END DO
  CALL OK(ABS(s - 1.0_DFP) .LT. tol, "sum of Li(0.3) is 1")
END BLOCK

! Test 3: every polynomial has order 3 and the given varname
BLOCK
  INTEGER(I4B) :: ii
  LOGICAL :: isok

  isok = .TRUE.
  DO ii = 1, 4
    isok = isok .AND. obj(ii)%GetOrder() .EQ. 3_I4B
    isok = isok .AND. obj(ii)%varname%chars() .EQ. "x"
  END DO
  CALL OK(isok, "order 3 and varname x")
END BLOCK

! Test 4: entry 2 equals the single polynomial Lagrange1D(2, x, ...)
BLOCK
  TYPE(Lagrange1D_) :: one

  one = Lagrange1D(i=2_I4B, x=x, order=3_I4B, varname="x")
  CALL OK(ALL(ABS(one%GetCoeff() - obj(2)%GetCoeff()) .LT. tol), &
          "obj(2) equals Lagrange1D(i=2, ...)")
  CALL one%DEALLOCATE()
END BLOCK

END PROGRAM main
