!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Evaluate the derivative of a polynomial of high order
!
! The cost of EvalGradient grows linearly with the order. The test uses
! the Chebyshev polynomial T_35, whose exact derivative is
! T_n'(cos(t)) = n sin(n t) / sin(t).
!
! AbstractOrthopol1D_ is abstract, so the test uses the child
! ChebyshevFirst1D_.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ChebyshevFirst1D_Class, ONLY: ChebyshevFirst1D_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: n = 35
REAL(DFP), PARAMETER :: tol = 1.0E-9_DFP
REAL(DFP), PARAMETER :: theta(3) = [0.4_DFP, 1.3_DFP, 2.5_DFP]
REAL(DFP), PARAMETER :: maxTime = 0.5_DFP
TYPE(ChebyshevFirst1D_) :: obj
REAL(DFP) :: cf(0:n - 1, 2), sc(0:n - 1, 2)

CALL e%SetQuietMode(math%yes)

CALL obj%GetCoeffScale(n=n, coeff=cf, scale=sc)
CALL obj%Initiate(varname="x", n=n, coeff=cf, scale=sc)

! Test 1: derivatives of T_35, obtained in a short time
BLOCK
  REAL(DFP) :: ans(3), t1, t2

  CALL CPU_TIME(t1)
  ans = obj%EvalGradient(COS(theta))
  CALL CPU_TIME(t2)

  CALL OK(ALL(ABS(ans - n * SIN(n * theta) / SIN(theta)) .LT. tol), &
          "T_35'(cos(t)) = 35 sin(35 t) / sin(t)")
  CALL OK(t2 - t1 .LT. maxTime, "EvalGradient of order 35 is fast")
END BLOCK

CALL obj%DEALLOCATE()

END PROGRAM main
