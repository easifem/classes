!> author: Shion Shimizu
! date: 2026-12-17
! summary: Initial guess of SDAlgorithm2_
!
! In the u-form, sol is a displacement. Its initial guess is the Newmark
! predictor
!   U~ = Un + h Vn + h^2 (1/2 - beta) An,
! where h = dt for Newmark, HHT and generalized-alpha, and h = theta dt
! for collocation. In the a-form, the initial guess is An.
!
! The Newmark relation is U = U~ + beta h^2 A. So sol = U~ means that the
! acceleration at the end of the step h is zero. Then the update with
! `acc` gives A(n+1) = 0, and A(n+1) = (1 - 1/theta) An for collocation.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE SDAlgorithm2_Class, ONLY: SDAlgorithm2_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP, dt = 0.1_DFP
TYPE(SDAlgorithm2_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: Newmark-beta, beta = 0.25 gives dt^2 / 4
BLOCK
  CALL obj%NewmarkBetaMethod(FORM="U")
  CALL CheckUForm("NEWM", h=dt)
  CALL OK(ABS(obj%initialGuess(3) - 0.0025_DFP) .LT. tol, &
          "NEWM: initialGuess(3) = dt^2 / 4")
  CALL CheckAForm("NEWM")
END BLOCK

! Test 2: HHT-alpha
BLOCK
  CALL obj%HHTAlphaMethod(FORM="U")
  CALL CheckUForm("HHTA", h=dt)
  CALL CheckAForm("HHTA")
END BLOCK

! Test 3: generalized-alpha
BLOCK
  CALL obj%GeneralizedAlphaMethod(FORM="U")
  CALL CheckUForm("GENA", h=dt)
  CALL CheckAForm("GENA")
END BLOCK

! Test 4: collocation, the step is theta dt
BLOCK
  CALL obj%CollocationMethod(FORM="U")
  CALL CheckUForm("COLL", h=1.4_DFP * dt)
  CALL CheckAForm("COLL")
END BLOCK

! Test 5: beta = 1/2 has no term of An, and its zero flag is true
BLOCK
  CALL obj%NewmarkBetaMethod(beta=0.5_DFP, FORM="U")
  CALL obj%Initiate(dt=dt)
  CALL OK(obj%initialGuess_zero(3) .AND. &
          .NOT. ANY(obj%initialGuess_zero(1:2)), &
          "beta = 1/2: zero flags")
END BLOCK

CONTAINS

! Checks the predictor of the u-form over the step h
SUBROUTINE CheckUForm(name, h)
  CHARACTER(*), INTENT(IN) :: name
  REAL(DFP), INTENT(IN) :: h

  REAL(DFP), PARAMETER :: x(3) = [1.0_DFP, -2.0_DFP, 3.0_DFP]
  REAL(DFP) :: sol, acc

  CALL obj%Initiate(dt=dt)
  CALL OK(.NOT. ANY(obj%initialGuess_zero), &
          name//" U: no coefficient is zero")
  CALL OK(ALL(ABS(obj%initialGuess &
                  - [1.0_DFP, h, h**2 * (0.5_DFP - obj%beta)]) &
              .LT. tol), name//" U: predictor")

  sol = DOT_PRODUCT(obj%initialGuess, x)
  acc = DOT_PRODUCT(obj%acc(1:3), x) + obj%acc(4) * sol
  CALL OK(ABS(acc - (1.0_DFP - 1.0_DFP / obj%theta) * x(3)) .LT. tol, &
          name//" U: zero acceleration at the end of the step")
END SUBROUTINE CheckUForm

! Checks that the a-form starts from An
SUBROUTINE CheckAForm(name)
  CHARACTER(*), INTENT(IN) :: name

  CALL obj%SetForm("A")
  CALL obj%Initiate(dt=dt)
  CALL OK(ALL(ABS(obj%initialGuess - [0.0_DFP, 0.0_DFP, 1.0_DFP]) &
              .LT. tol), name//" A: initial guess is An")
END SUBROUTINE CheckAForm

END PROGRAM main
