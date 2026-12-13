!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Evaluate a 1D polynomial at many points
!
! EvalVector returns one value for each entry of x.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Polynomial1D_Class, ONLY: Polynomial1D
USE Polynomial1D_Class, ONLY: Polynomial1D_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(Polynomial1D_) :: p

CALL e%SetQuietMode(math%yes)

! p = 1 + 2x + 3x^2
p = Polynomial1D(coeff=[1.0_DFP, 2.0_DFP, 3.0_DFP], &
                 degree=[0_I4B, 1_I4B, 2_I4B], varname="x")

! Test 1: values at x = -1, 0, 1, 2 are 2, 1, 6, 17
BLOCK
  REAL(DFP) :: ans(4)

  ans = p%EvalVector([-1.0_DFP, 0.0_DFP, 1.0_DFP, 2.0_DFP])
  CALL OK(ALL(ABS(ans - [2.0_DFP, 1.0_DFP, 6.0_DFP, 17.0_DFP]) &
              .LT. tol), "values at -1, 0, 1, 2")
END BLOCK

! Test 2: each entry equals EvalScalar at that point
BLOCK
  REAL(DFP) :: x(3), ans(3)

  x = [0.25_DFP, 0.5_DFP, 0.75_DFP]
  ans = p%EvalVector(x)
  CALL OK(ABS(ans(2) - p%EvalScalar(x(2))) .LT. tol, &
          "EvalVector matches EvalScalar")
END BLOCK

CALL p%DEALLOCATE()
END PROGRAM main
