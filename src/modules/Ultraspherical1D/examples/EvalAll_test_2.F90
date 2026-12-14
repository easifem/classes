!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Evaluate degrees 0 to n at several points with EvalAll
!
! EvalAll(n, x) with an array x returns a matrix. Row i holds the
! values of the polynomials of degree 0 to n at x(i). For lambda = 1,
! U(0:3) is [1, 1, 0, -1] at x = 0.5 and [1, -1, 0, 1] at x = -0.5.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE UltrasphericalSpace1D_Class, ONLY: UltrasphericalSpace1D
USE UltrasphericalSpace1D_Class, ONLY: UltrasphericalSpace1D_
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
TYPE(UltrasphericalSpace1D_) :: obj

CALL e%SetQuietMode(math%yes)
obj = UltrasphericalSpace1D(lambda=1.0_DFP)

! Test 1: degrees 0 to 3 at x = 0.5 and x = -0.5
BLOCK
  REAL(DFP) :: ans(2, 4), expected(2, 4)

  expected(1, :) = [1.0_DFP, 1.0_DFP, 0.0_DFP, -1.0_DFP]
  expected(2, :) = [1.0_DFP, -1.0_DFP, 0.0_DFP, 1.0_DFP]
  ans = obj%EvalAll(3_I4B, [0.5_DFP, -0.5_DFP])
  CALL OK(ALL(ABS(ans - expected) .LT. tol), "U(0:3) at two points")
END BLOCK

! Test 2: each row agrees with the scalar EvalAll
BLOCK
  REAL(DFP) :: x(3), ans(3, 5)
  INTEGER(I4B) :: i
  LOGICAL :: isok

  x = [-0.9_DFP, 0.1_DFP, 0.7_DFP]
  ans = obj%EvalAll(4_I4B, x)
  isok = .TRUE.
  DO i = 1, SIZE(x)
    isok = isok .AND. &
           ALL(ABS(ans(i, :) - obj%EvalAll(4_I4B, x(i))) .LT. tol)
  END DO
  CALL OK(isok, "rows agree with scalar EvalAll")
END BLOCK

CALL obj%DEALLOCATE()

END PROGRAM main
