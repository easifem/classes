!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Evaluate an orthogonal polynomial with the recurrence tree
!
! Eval (binding EvalScalar) evaluates the polynomial of the node at one
! point. It uses the three-term recurrence
! P_n = (x - a_{n-1}) s1 P_{n-1} - b_{n-1} s2 P_{n-2}.
!
! The recurrence coefficients are those of monic Legendre polynomials:
! P_1 = x, P_2 = x^2 - 1/3, P_3 = x^3 - 3x/5.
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
REAL(DFP), PARAMETER :: xs(5) = [-1.0_DFP, -0.5_DFP, 0.0_DFP, &
                                 0.3_DFP, 1.0_DFP]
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

! Test 1: P_3 at several points
BLOCK
  INTEGER(I4B) :: ii
  REAL(DFP) :: x

  DO ii = 1, SIZE(xs)
    x = xs(ii)
    CALL OK(ABS(obj%Eval(x) - (x**3 - 0.6_DFP * x)) .LT. tol, &
            "P_3(x) = x^3 - 3x/5")
  END DO
END BLOCK

! Test 2: the nodes of order 2, 1 and 0 of the tree
BLOCK
  CLASS(AbstractOrthopol1D_), POINTER :: p2, p1, p0
  INTEGER(I4B) :: ii
  REAL(DFP) :: x

  p2 => obj%GetJn1Pointer()
  p1 => p2%GetJn1Pointer()
  p0 => p1%GetJn1Pointer()

  DO ii = 1, SIZE(xs)
    x = xs(ii)
    CALL OK(ABS(p2%Eval(x) - (x**2 - 1.0_DFP / 3.0_DFP)) .LT. tol, &
            "P_2(x) = x^2 - 1/3")
    CALL OK(ABS(p1%Eval(x) - x) .LT. tol, "P_1(x) = x")
    CALL OK(ABS(p0%Eval(x) - 1.0_DFP) .LT. tol, "P_0(x) = 1")
  END DO
  NULLIFY (p2, p1, p0)
END BLOCK

! Test 3: scale factors s1 and s2 enter the recurrence
! With s1 = 2 and s2 = 3 for all orders:
! P_1 = 2x, P_2 = 2x P_1 - 3 b_1 P_0 = 4x^2 - 1
BLOCK
  TYPE(Jacobi1D_) :: obj2
  REAL(DFP) :: c2(0:1, 2), s2(0:1, 2), x

  c2(:, 1) = 0.0_DFP
  c2(0, 2) = 2.0_DFP
  c2(1, 2) = 1.0_DFP / 3.0_DFP
  s2(:, 1) = 2.0_DFP
  s2(:, 2) = 3.0_DFP
  CALL obj2%Initiate(varname="x", n=2_I4B, coeff=c2, scale=s2)
  x = 0.7_DFP
  CALL OK(ABS(obj2%Eval(x) - (4.0_DFP * x**2 - 1.0_DFP)) .LT. tol, &
          "scaled recurrence P_2 = 4x^2 - 1")
  CALL obj2%DEALLOCATE()
END BLOCK

! Test 4: a non-zero alpha shifts x in the recurrence
! With a_0 = 0.5: P_1 = x - 0.5
BLOCK
  TYPE(Jacobi1D_) :: obj3
  REAL(DFP) :: c3(0:0, 2), s3(0:0, 2), x

  c3(0, 1) = 0.5_DFP
  c3(0, 2) = 2.0_DFP
  s3 = 1.0_DFP
  CALL obj3%Initiate(varname="x", n=1_I4B, coeff=c3, scale=s3)
  x = 0.2_DFP
  CALL OK(ABS(obj3%Eval(x) - (x - 0.5_DFP)) .LT. tol, &
          "P_1 = x - a_0")
  CALL obj3%DEALLOCATE()
END BLOCK

CALL obj%DEALLOCATE()

END PROGRAM main
