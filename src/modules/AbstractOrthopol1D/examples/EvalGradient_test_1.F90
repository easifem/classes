!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Evaluate the derivative of an orthogonal polynomial
!
! EvalGradient (binding of Orthopol_EvalGradientScalar) differentiates
! the three-term recurrence:
! P_n' = (x - a_{n-1}) s1 P_{n-1}' - b_{n-1} s2 P_{n-2}' + s1 P_{n-1}.
!
! The recurrence coefficients are those of monic Legendre polynomials:
! P_1' = 1, P_2' = 2x, P_3' = 3x^2 - 3/5.
!
! AbstractOrthopol1D_ is abstract, so the test uses the child Jacobi1D_.

PROGRAM main
USE AbstractOrthopol1D_Class, ONLY: AbstractOrthopol1D_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Jacobi1D_Class, ONLY: Jacobi1D_
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: n = 3
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP), PARAMETER :: xs(4) = [-1.0_DFP, -0.25_DFP, 0.4_DFP, 1.0_DFP]
TYPE(Jacobi1D_) :: obj
REAL(DFP) :: cf(0:n - 1, 2), sc(0:n - 1, 2)
INTEGER(I4B) :: k

CALL e%SetQuietMode(math%yes)

cf(:, 1) = 0.0_DFP
cf(0, 2) = 2.0_DFP
DO k = 1, n - 1
  cf(k, 2) = REAL(k * k, DFP) / REAL(4 * k * k - 1, DFP)
END DO
sc = 1.0_DFP

CALL obj%Initiate(varname="x", n=n, coeff=cf, scale=sc)

! Test 1: derivative of P_3 at several points
BLOCK
  INTEGER(I4B) :: ii
  REAL(DFP) :: x

  DO ii = 1, SIZE(xs)
    x = xs(ii)
    CALL OK(ABS(obj%EvalGradient(x) - (3.0_DFP * x**2 - 0.6_DFP)) &
            .LT. tol, "P_3'(x) = 3x^2 - 3/5")
  END DO
END BLOCK

! Test 2: derivatives of the nodes of order 2, 1 and 0
BLOCK
  CLASS(AbstractOrthopol1D_), POINTER :: p2, p1, p0
  INTEGER(I4B) :: ii
  REAL(DFP) :: x

  p2 => obj%GetJn1Pointer()
  p1 => p2%GetJn1Pointer()
  p0 => p1%GetJn1Pointer()

  DO ii = 1, SIZE(xs)
    x = xs(ii)
    CALL OK(ABS(p2%EvalGradient(x) - 2.0_DFP * x) .LT. tol, &
            "P_2'(x) = 2x")
    CALL OK(ABS(p1%EvalGradient(x) - 1.0_DFP) .LT. tol, "P_1'(x) = 1")
    CALL OK(ABS(p0%EvalGradient(x)) .LT. tol, "P_0'(x) = 0")
  END DO
  NULLIFY (p2, p1, p0)
END BLOCK

! Test 3: central difference of Eval agrees with EvalGradient
BLOCK
  REAL(DFP) :: x, h, fd

  x = 0.37_DFP
  h = 1.0E-5_DFP
  fd = (obj%Eval(x + h) - obj%Eval(x - h)) / (2.0_DFP * h)
  CALL OK(ABS(fd - obj%EvalGradient(x)) .LT. 1.0E-8_DFP, &
          "EvalGradient matches finite difference of Eval")
END BLOCK

CALL obj%DEALLOCATE()

END PROGRAM main
