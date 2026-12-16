!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Evaluate an orthogonal polynomial of high order
!
! The cost of Eval grows linearly with the order. The test evaluates the
! Chebyshev polynomial T_40, whose exact value is
! T_n(cos(t)) = cos(n t).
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

INTEGER(I4B), PARAMETER :: n = 40
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), PARAMETER :: theta(3) = [0.4_DFP, 1.3_DFP, 2.5_DFP]
REAL(DFP), PARAMETER :: maxTime = 0.5_DFP
TYPE(ChebyshevFirst1D_) :: obj
REAL(DFP) :: cf(0:n - 1, 2), sc(0:n - 1, 2)

CALL e%SetQuietMode(math%yes)

CALL obj%GetCoeffScale(n=n, coeff=cf, scale=sc)
CALL obj%Initiate(varname="x", n=n, coeff=cf, scale=sc)

! Test 1: values of T_40, obtained in a short time
BLOCK
  REAL(DFP) :: ans(3), t1, t2

  CALL CPU_TIME(t1)
  ans = obj%EvalScalar(COS(theta))
  CALL CPU_TIME(t2)

  CALL OK(ALL(ABS(ans - COS(n * theta)) .LT. tol), &
          "T_40(cos(t)) = cos(40 t)")
  CALL OK(t2 - t1 .LT. maxTime, "Eval of order 40 is fast")
END BLOCK

CALL obj%DEALLOCATE()

END PROGRAM main
