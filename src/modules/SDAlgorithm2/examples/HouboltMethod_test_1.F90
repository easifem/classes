!> author: Shion Shimizu
! date: 2026-12-17
! summary: HouboltMethod of SDAlgorithm2_
!
! The method is the single-step Houbolt method of Chung and Hulbert,
! Comput. Methods Appl. Mech. Engrg. 118 (1994) 1-11. The equation and box
! numbers are those of the paper. The model problem is
! m u'' + c u' + k u = f(t) with one unknown. Tests 2, 3 and 5 use
! gamma1 = 3/2, 1 and 1/2.
!
!- Test 1: HouboltMethod stores gamma1 and beta1 = (1/2 + gamma1)/2, and
!  keeps the form and the force evaluation option.
!- Test 2: both forms give u, v and a of Box 1, with damping and a force.
!- Test 3: without damping, u satisfies the recurrence of the classical
!  Houbolt method, which uses four displacements.
!- Test 4: gamma1 = 3/2 is the generalized-alpha method with rhoInf = 0
!  (remark in section 2.3).
!- Test 5: u is second order accurate. v is second order for gamma1 = 3/2
!  and first order for the others. beta1 a converges to u'' with first
!  order.
!- Test 6: with w dt = 100 the solution is damped. v overshoots in the
!  first step for gamma1 = 3/2, but not for gamma1 = 1/2 (section 2.4).
!- Test 7: a constant acceleration is exact for gamma1 = 3/2.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE Display_Method, ONLY: ToString
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE SDAlgorithm2_Class, ONLY: SDAlgorithm2_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), PARAMETER :: gammas(3) = [1.5_DFP, 1.0_DFP, 0.5_DFP]
TYPE(SDAlgorithm2_) :: obj
INTEGER(I4B) :: ii

CALL e%SetQuietMode(math%yes)

! Test 1: parameters, form and option
BLOCK
  CALL obj%HouboltMethod()
  CALL OK(obj%name .EQ. "HOUB", "name = HOUB")
  CALL OK(ABS(obj%gamma - 1.5_DFP) .LT. tol .AND. &
          ABS(obj%beta - 1.0_DFP) .LT. tol, &
          "default gamma1 = 3/2, beta1 = 1")
  CALL OK(obj%GetForm() .EQ. "U", "default form = U")
  CALL OK(.NOT. obj%IsInitiated(), "not initiated")
  CALL obj%HouboltMethod(gamma1=0.5_DFP, FORM="a")
  CALL OK(ABS(obj%gamma - 0.5_DFP) .LT. tol .AND. &
          ABS(obj%beta - 0.5_DFP) .LT. tol, "gamma1 = 1/2, beta1 = 1/2")
  CALL OK(obj%GetForm() .EQ. "A", "argument form")
  CALL obj%SetForceEvaluation("evaluate")
  CALL obj%HouboltMethod()
  CALL OK(obj%GetForm() .EQ. "A", "form is kept")
  CALL OK(obj%GetForceEvaluation() .EQ. "E", "option is kept")
  CALL obj%DEALLOCATE()
END BLOCK

DO ii = 1, SIZE(gammas)
  ! Test 2: u, v and a of Box 1
  CALL CompareWithBox1(gammas(ii), "U", GammaLabel(gammas(ii)))
  CALL CompareWithBox1(gammas(ii), "A", GammaLabel(gammas(ii)))
  ! Test 3: recurrence of the classical method
  CALL CheckRecurrence(gammas(ii), GammaLabel(gammas(ii)))
  ! Test 5: order of accuracy
  CALL CheckOrder(gammas(ii), GammaLabel(gammas(ii)))
END DO

! Test 4: generalized-alpha with rhoInf = 0
BLOCK
  CALL CompareWithGeneralizedAlpha("U")
  CALL CompareWithGeneralizedAlpha("A")
END BLOCK

! Test 6: large step, w dt = 100
BLOCK
  REAL(DFP), PARAMETER :: mck(3) = [1.0_DFP, 0.0_DFP, 1.0E4_DFP]
  REAL(DFP) :: x(3), v1
  INTEGER(I4B) :: jj, n

  DO jj = 1, 3, 2
    CALL obj%HouboltMethod(gamma1=gammas(jj), FORM="U")
    CALL obj%Initiate(dt=1.0_DFP)
    x = [1.0_DFP, 0.0_DFP, -mck(3)]
    x = OneStep(obj, mck, x, 0.0_DFP, 0.0_DFP)
    v1 = ABS(x(2))
    DO n = 2, 50
      x = OneStep(obj, mck, x, 0.0_DFP, 0.0_DFP)
    END DO
    CALL OK(ABS(x(1)) .LT. 1.0E-6_DFP, "w dt = 100: u is damped")
    IF (jj .EQ. 1) THEN
      CALL OK(v1 .GT. 1.0E3_DFP, "gamma1 = 3/2: v overshoots")
    ELSE
      CALL OK(v1 .LT. 2.0_DFP, "gamma1 = 1/2: v does not overshoot")
    END IF
  END DO
END BLOCK

! Test 7: m u'' = 2 with u(0) = 1, v(0) = 3 gives u = 1 + 3 t + t^2
BLOCK
  REAL(DFP), PARAMETER :: mck(3) = [1.0_DFP, 0.0_DFP, 0.0_DFP]
  REAL(DFP) :: x(3)
  INTEGER(I4B) :: n

  CALL obj%HouboltMethod(FORM="U")
  CALL obj%Initiate(dt=0.1_DFP)
  x = [1.0_DFP, 3.0_DFP, 2.0_DFP]
  DO n = 1, 10
    x = OneStep(obj, mck, x, 2.0_DFP, 2.0_DFP)
  END DO
  CALL OK(ALL(ABS(x - [5.0_DFP, 5.0_DFP, 2.0_DFP]) .LT. tol), &
          "constant acceleration is exact")
  CALL OK(ABS(obj%GetForceTime(1.0_DFP) - 1.1_DFP) .LT. tol, &
          "force time is t(n+1)")
END BLOCK

CONTAINS

! One step as in a kernel; mck = (m, c, k), x = (u, v, a), f1 and f2 are
! the forces at tn and t(n+1)
FUNCTION OneStep(algo, mck, x, f1, f2) RESULT(ans)
  TYPE(SDAlgorithm2_), INTENT(IN) :: algo
  REAL(DFP), INTENT(IN) :: mck(3), x(3), f1, f2
  REAL(DFP) :: ans(3)

  REAL(DFP) :: rhs, y(4)

  rhs = DOT_PRODUCT(mck, algo%rhs_u1) * x(1) &
        + DOT_PRODUCT(mck, algo%rhs_v1) * x(2) &
        + DOT_PRODUCT(mck, algo%rhs_a1) * x(3) &
        + algo%rhs_f1 * f1 + algo%rhs_f2 * f2
  y = [x, rhs / DOT_PRODUCT(algo%tanmat, mck)]
  ans = [DOT_PRODUCT(algo%dis, y), DOT_PRODUCT(algo%vel, y), &
         DOT_PRODUCT(algo%acc, y)]
END FUNCTION OneStep

! One step of Box 1, equations (29) to (31), solved for a(n+1)
FUNCTION Box1Step(gamma1, h, mck, x, f2) RESULT(ans)
  REAL(DFP), INTENT(IN) :: gamma1, h, mck(3), x(3), f2
  REAL(DFP) :: ans(3)

  REAL(DFP) :: beta1, ak1, ac1, ac, u, v, a

  beta1 = 0.5_DFP * (0.5_DFP + gamma1)
  ak1 = 1.0_DFP / (2.0_DFP * beta1)
  ac1 = (1.0_DFP + beta1) / (2.0_DFP * beta1)**2
  ac = (beta1 - 1.0_DFP) / (2.0_DFP * beta1)**2
  u = x(1) + h * x(2) + (0.5_DFP - beta1) * h**2 * x(3)
  v = x(2) + 0.5_DFP * (0.5_DFP - gamma1) * h * x(3)
  a = (ak1 * f2 + 0.5_DFP * mck(1) * x(3) - ac1 * mck(2) * v &
       - ac * mck(2) * x(2) - ak1 * mck(3) * u) &
      / (mck(1) + ac1 * mck(2) * gamma1 * h + ak1 * mck(3) * beta1 * h**2)
  ans = [u + beta1 * h**2 * a, v + gamma1 * h * a, a]
END FUNCTION Box1Step

! Compares 50 steps with Box 1
! Returns the label of the tests for gamma1
FUNCTION GammaLabel(gamma1) RESULT(ans)
  REAL(DFP), INTENT(IN) :: gamma1
  CHARACTER(:), ALLOCATABLE :: ans

  ans = "gamma1 = "//ToString(gamma1)
END FUNCTION GammaLabel

SUBROUTINE CompareWithBox1(gamma1, form, label)
  REAL(DFP), INTENT(IN) :: gamma1
  CHARACTER(*), INTENT(IN) :: form, label

  REAL(DFP), PARAMETER :: h = 0.1_DFP
  REAL(DFP), PARAMETER :: mck(3) = [2.0_DFP, 0.7_DFP, 5.0_DFP]
  REAL(DFP) :: x(3), y(3), t, err
  INTEGER(I4B) :: n

  CALL obj%HouboltMethod(gamma1=gamma1, FORM=form)
  CALL obj%Initiate(dt=h)
  x = [1.0_DFP, -0.5_DFP, 0.0_DFP]
  x(3) = (Force(0.0_DFP) - mck(2) * x(2) - mck(3) * x(1)) / mck(1)
  y = x
  err = 0.0_DFP
  DO n = 1, 50
    t = REAL(n, DFP) * h
    x = OneStep(obj, mck, x, Force(t - h), Force(t))
    y = Box1Step(gamma1, h, mck, y, Force(t))
    err = MAX(err, MAXVAL(ABS(x - y)))
  END DO
  CALL OK(err .LT. tol, label//", "//form//"-form: same as Box 1")
END SUBROUTINE CompareWithBox1

! Residual of the classical method without damping; w(1:4) holds u at
! t(n+1), tn, t(n-1) and t(n-2)
SUBROUTINE CheckRecurrence(gamma1, label)
  REAL(DFP), INTENT(IN) :: gamma1
  CHARACTER(*), INTENT(IN) :: label

  REAL(DFP), PARAMETER :: h = 0.1_DFP
  REAL(DFP), PARAMETER :: mck(3) = [2.0_DFP, 0.0_DFP, 5.0_DFP]
  REAL(DFP), PARAMETER :: c(4) = [2.0_DFP, -5.0_DFP, 4.0_DFP, -1.0_DFP]
  REAL(DFP) :: x(3), w(4), t, err
  INTEGER(I4B) :: n

  CALL obj%HouboltMethod(gamma1=gamma1, FORM="U")
  CALL obj%Initiate(dt=h)
  x = [1.0_DFP, -0.5_DFP, 0.0_DFP]
  x(3) = (Force(0.0_DFP) - mck(3) * x(1)) / mck(1)
  w = 0.0_DFP
  w(1) = x(1)
  err = 0.0_DFP
  DO n = 1, 50
    t = REAL(n, DFP) * h
    x = OneStep(obj, mck, x, Force(t - h), Force(t))
    w = [x(1), w(1:3)]
    IF (n .GE. 3) THEN
      err = MAX(err, ABS(mck(1) * DOT_PRODUCT(c, w) / h**2 &
                         + mck(3) * w(1) - Force(t)))
    END IF
  END DO
  CALL OK(err .LT. tol, label//": recurrence of the classical method")
END SUBROUTINE CheckRecurrence

! Same coefficients as generalized-alpha with rhoInf = 0
SUBROUTINE CompareWithGeneralizedAlpha(form)
  CHARACTER(*), INTENT(IN) :: form

  TYPE(SDAlgorithm2_) :: gena

  CALL obj%HouboltMethod(gamma1=1.5_DFP, FORM=form)
  CALL obj%Initiate(dt=0.1_DFP)
  CALL gena%GeneralizedAlphaMethod(rhoInf=0.0_DFP, FORM=form)
  CALL gena%Initiate(dt=0.1_DFP)
  CALL OK(ALL(ABS(obj%tanmat - gena%tanmat) .LT. tol) .AND. &
          ALL(ABS(obj%rhs_u1 - gena%rhs_u1) .LT. tol) .AND. &
          ALL(ABS(obj%rhs_v1 - gena%rhs_v1) .LT. tol) .AND. &
          ALL(ABS(obj%rhs_a1 - gena%rhs_a1) .LT. tol) .AND. &
          ABS(obj%rhs_f1 - gena%rhs_f1) .LT. tol .AND. &
          ABS(obj%rhs_f2 - gena%rhs_f2) .LT. tol, &
          form//"-form: balance of generalized-alpha, rhoInf = 0")
  CALL OK(ALL(ABS(obj%dis - gena%dis) .LT. tol) .AND. &
          ALL(ABS(obj%vel - gena%vel) .LT. tol) .AND. &
          ALL(ABS(obj%acc - gena%acc) .LT. tol), &
          form//"-form: update of generalized-alpha, rhoInf = 0")
END SUBROUTINE CompareWithGeneralizedAlpha

! Halving dt divides a first order error by 2 and a second order error
! by 4
SUBROUTINE CheckOrder(gamma1, label)
  REAL(DFP), INTENT(IN) :: gamma1
  CHARACTER(*), INTENT(IN) :: label

  REAL(DFP) :: ratio(3), vratio

  ratio = ErrorAtOne(gamma1, 400) / ErrorAtOne(gamma1, 800)
  vratio = 2.0_DFP
  IF (gamma1 .GT. 1.4_DFP) vratio = 4.0_DFP
  CALL OK(ABS(ratio(1) - 4.0_DFP) .LT. 0.1_DFP, &
          label//": u is second order")
  CALL OK(ABS(ratio(2) - vratio) .LT. 0.3_DFP, label//": order of v")
  CALL OK(ABS(ratio(3) - 2.0_DFP) .LT. 0.1_DFP, &
          label//": beta1 a is first order")
END SUBROUTINE CheckOrder

! Errors of u, v and beta1 a at t = 1 with nstep steps, with damping and
! the force of the exact solution u = COS(2 t) + 0.3 SIN(t)
FUNCTION ErrorAtOne(gamma1, nstep) RESULT(ans)
  REAL(DFP), INTENT(IN) :: gamma1
  INTEGER(I4B), INTENT(IN) :: nstep
  REAL(DFP) :: ans(3)

  REAL(DFP), PARAMETER :: mck(3) = [2.0_DFP, 0.7_DFP, 5.0_DFP]
  REAL(DFP) :: x(3), h, t, y(3)
  INTEGER(I4B) :: n

  h = 1.0_DFP / REAL(nstep, DFP)
  CALL obj%HouboltMethod(gamma1=gamma1, FORM="U")
  CALL obj%Initiate(dt=h)
  x = Exact(0.0_DFP)
  DO n = 1, nstep
    t = REAL(n, DFP) * h
    y = Exact(t)
    x = OneStep(obj, mck, x, 0.0_DFP, &
                mck(1) * y(3) + mck(2) * y(2) + mck(3) * y(1))
  END DO
  x(3) = obj%beta * x(3)
  ans = ABS(x - y)
END FUNCTION ErrorAtOne

! Exact u, v and a of ErrorAtOne
FUNCTION Exact(t) RESULT(ans)
  REAL(DFP), INTENT(IN) :: t
  REAL(DFP) :: ans(3)

  ans(1) = COS(2.0_DFP * t) + 0.3_DFP * SIN(t)
  ans(2) = -2.0_DFP * SIN(2.0_DFP * t) + 0.3_DFP * COS(t)
  ans(3) = -4.0_DFP * COS(2.0_DFP * t) - 0.3_DFP * SIN(t)
END FUNCTION Exact

! Force of tests 2 and 3
FUNCTION Force(t) RESULT(ans)
  REAL(DFP), INTENT(IN) :: t
  REAL(DFP) :: ans

  ans = 3.0_DFP * SIN(2.0_DFP * t) + 1.0_DFP
END FUNCTION Force

END PROGRAM main
