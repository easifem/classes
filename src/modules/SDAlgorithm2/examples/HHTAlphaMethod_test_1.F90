!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: HHTAlphaMethod of SDAlgorithm2_
!
! HHTAlphaMethod stores the parameters of the Hilber-Hughes-Taylor
! method as a generalized-alpha method with alphaM = 0 and
! alphaF = -alpha.
!
!- Test 1: the default alpha = -0.3 gives alphaF = 0.3,
!  beta = (1 - alpha)^2 / 4 = 0.4225 and gamma = (1 - 2 alpha) / 2 = 0.8.
!- Test 2: alpha = -0.1 gives beta = 0.3025 and gamma = 0.6.
!- Test 3: given beta and gamma replace the defaults.
!- Test 4: with dt = 0.1 and the default alpha, the u-form gives
!  tanmat(3) = 0.7, rhs_u1(3) = -0.3 and the force time tn + 0.07.
!- Test 5: alpha = 0 is the Newmark method with the same beta, gamma.

PROGRAM main
USE GlobalData, ONLY: DFP
USE SDAlgorithm2_Class, ONLY: SDAlgorithm2_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
TYPE(SDAlgorithm2_) :: obj

! Test 1: default parameters
BLOCK
  CALL obj%HHTAlphaMethod()
  CALL OK(obj%name .EQ. "HHTA", "name = HHTA")
  CALL OK(ABS(obj%alphaM) .LT. tol, "alphaM = 0")
  CALL OK(ABS(obj%alphaF - 0.3_DFP) .LT. tol, "alphaF = 0.3")
  CALL OK(ABS(obj%beta - 0.4225_DFP) .LT. tol, "beta = 0.4225")
  CALL OK(ABS(obj%gamma - 0.8_DFP) .LT. tol, "gamma = 0.8")
  CALL OK(obj%GetForm() .EQ. "U", "form = U")
  CALL OK(.NOT. obj%IsInitiated(), "not initiated")
END BLOCK

! Test 2: alpha = -0.1
BLOCK
  CALL obj%HHTAlphaMethod(alpha=-0.1_DFP, FORM="A")
  CALL OK(ABS(obj%alphaF - 0.1_DFP) .LT. tol, "alpha = -0.1: alphaF")
  CALL OK(ABS(obj%beta - 0.3025_DFP) .LT. tol, "alpha = -0.1: beta")
  CALL OK(ABS(obj%gamma - 0.6_DFP) .LT. tol, "alpha = -0.1: gamma")
  CALL OK(obj%GetForm() .EQ. "A", "alpha = -0.1: form = A")
END BLOCK

! Test 3: beta and gamma given
BLOCK
  CALL obj%HHTAlphaMethod(alpha=-0.2_DFP, beta=0.3_DFP, gamma=0.7_DFP)
  CALL OK(ABS(obj%beta - 0.3_DFP) .LT. tol .AND. &
          ABS(obj%gamma - 0.7_DFP) .LT. tol, "given beta and gamma")
END BLOCK

! Test 4: u-form coefficients of K and the force time. Test 2 selected
! the a-form, and the method keeps it, so select the u-form.
BLOCK
  CALL obj%HHTAlphaMethod(FORM="U")
  CALL obj%Initiate(dt=0.1_DFP)
  CALL OK(ABS(obj%tanmat(3) - 0.7_DFP) .LT. tol, "tanmat(3) = 0.7")
  CALL OK(ABS(obj%rhs_u1(3) + 0.3_DFP) .LT. tol, "rhs_u1(3) = -0.3")
  CALL OK(ABS(obj%GetForceTime(1.0_DFP) - 1.07_DFP) .LT. tol, &
          "GetForceTime(1) = 1.07")
END BLOCK

! Test 5: alpha = 0 is Newmark
BLOCK
  TYPE(SDAlgorithm2_) :: newm

  CALL obj%HHTAlphaMethod(alpha=0.0_DFP)
  CALL obj%Initiate(dt=0.1_DFP)
  CALL newm%NewmarkBetaMethod(beta=0.25_DFP, gamma=0.5_DFP)
  CALL newm%Initiate(dt=0.1_DFP)
  CALL OK(ALL(ABS(obj%tanmat - newm%tanmat) .LT. tol) .AND. &
          ALL(ABS(obj%rhs_u1 - newm%rhs_u1) .LT. tol) .AND. &
          ALL(ABS(obj%rhs_v1 - newm%rhs_v1) .LT. tol) .AND. &
          ALL(ABS(obj%rhs_a1 - newm%rhs_a1) .LT. tol) .AND. &
          ALL(ABS(obj%acc - newm%acc) .LT. tol), &
          "alpha = 0 gives the Newmark coefficients")
END BLOCK

END PROGRAM main
