!> author: Shion Shimizu
! date: 2026-12-26
! summary: GeneralizedAlphaMethod of SingleSolveSDAlgorithm2_ gives the
!   coefficients of SDAlgorithm2_
!
! For each form ("U", "A") and each force evaluation ("I", "E"), the
! coefficients after Initiate(dt) are those of SDAlgorithm2_ with the
! same parameters.
!
!- Test 1: the default rhoInf = 0.8.
!- Test 2: rhoInf = 0.5 and alphaF = 0.4.
!- Test 3: the weights of the balance are (alphaM, 1 - alphaM) and
!  (alphaF, 1 - alphaF), and the force time is 1 - alphaF.
!- Test 4: the states of the substep. In the a-form, the displacement
!  and the velocity follow the Newmark relations and the acceleration
!  is the unknown. In the u-form, the displacement is the unknown.

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE SDAlgorithm2_Class, ONLY: SDAlgorithm2_
USE SingleSolveSDAlgorithm2_Class, ONLY: SingleSolveSDAlgorithm2_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP), PARAMETER :: dt = 0.1_DFP
CHARACTER(1), PARAMETER :: forms(2) = ["U", "A"]
CHARACTER(1), PARAMETER :: fevals(2) = ["I", "E"]
TYPE(SingleSolveSDAlgorithm2_) :: obj
TYPE(SDAlgorithm2_) :: old
INTEGER(I4B) :: ii, jj

! Test 1: default parameters
DO ii = 1, 2
  DO jj = 1, 2
    CALL obj%SetForceEvaluation(fevals(jj))
    CALL old%SetForceEvaluation(fevals(jj))
    CALL obj%GeneralizedAlphaMethod(FORM=forms(ii))
    CALL old%GeneralizedAlphaMethod(FORM=forms(ii))
    CALL obj%Initiate(dt)
    CALL old%Initiate(dt)
    CALL OK(SameAsOld(obj, old), "defaults, form "//forms(ii)// &
            ", force "//fevals(jj)//": same as SDAlgorithm2_")
  END DO
END DO

! Test 2: rhoInf = 0.5 and alphaF = 0.4
DO ii = 1, 2
  DO jj = 1, 2
    CALL obj%SetForceEvaluation(fevals(jj))
    CALL old%SetForceEvaluation(fevals(jj))
    CALL obj%GeneralizedAlphaMethod(rhoInf=0.5_DFP, alphaF=0.4_DFP, &
                                    FORM=forms(ii))
    CALL old%GeneralizedAlphaMethod(rhoInf=0.5_DFP, alphaF=0.4_DFP, &
                                    FORM=forms(ii))
    CALL obj%Initiate(dt)
    CALL old%Initiate(dt)
    CALL OK(SameAsOld(obj, old), "rhoInf = 0.5, form "//forms(ii)// &
            ", force "//fevals(jj)//": same as SDAlgorithm2_")
  END DO
END DO

! Test 3: weights of the balance for rhoInf = 0.8, alphaM = 1/3 and
! alphaF = 4/9
BLOCK
  REAL(DFP) :: am, af

  CALL obj%GeneralizedAlphaMethod(FORM="A")
  CALL obj%Initiate(dt)
  am = 0.6_DFP / 1.8_DFP
  af = 0.8_DFP / 1.8_DFP
  CALL OK(TRIM(obj%name) .EQ. "GENA", "name = GENA")
  CALL OK(Near(obj%massWeight(:, 1), [am, 1.0_DFP - am]), &
          "massWeight = (alphaM, 1 - alphaM)")
  CALL OK(Near(obj%dampWeight(:, 1), [af, 1.0_DFP - af]), &
          "dampWeight = (alphaF, 1 - alphaF)")
  CALL OK(Near(obj%fintWeight(:, 1), [af, 1.0_DFP - af]), &
          "fintWeight = (alphaF, 1 - alphaF)")
  CALL OK(Near(obj%forceTime, [1.0_DFP - af]), "forceTime = 1 - alphaF")
END BLOCK

! Test 4: states of the substep in both forms
BLOCK
  REAL(DFP) :: b, g, d

  b = obj%beta
  g = obj%gamma
  d = b * dt**2
  CALL OK(Near(obj%stateDis(:, 1), [1.0_DFP, dt, dt**2 * (0.5_DFP - b), &
                                    d]), "a-form stateDis: Newmark")
  CALL OK(Near(obj%stateVel(:, 1), [0.0_DFP, 1.0_DFP, &
                                    dt * (1.0_DFP - g), g * dt]), &
          "a-form stateVel: Newmark")
  CALL OK(Near(obj%stateAcc(:, 1), [0.0_DFP, 0.0_DFP, 0.0_DFP, 1.0_DFP]), &
          "a-form stateAcc: the unknown")

  CALL obj%SetForm("U")
  CALL obj%Initiate(dt)
  CALL OK(Near(obj%stateDis(:, 1), [0.0_DFP, 0.0_DFP, 0.0_DFP, 1.0_DFP]), &
          "u-form stateDis: the unknown")
  CALL OK(Near(obj%stateAcc(:, 1), [-1.0_DFP, -dt, &
                                    -dt**2 * (0.5_DFP - b), 1.0_DFP] / d), &
          "u-form stateAcc from the Newmark relation")
END BLOCK

CONTAINS

! True if a and b agree within the relative tolerance tol
FUNCTION Near(a, b) RESULT(ans)
  REAL(DFP), INTENT(IN) :: a(:)
  REAL(DFP), INTENT(IN) :: b(:)
  LOGICAL(LGT) :: ans

  ans = ALL(ABS(a - b) .LE. tol * MAX(1.0_DFP, ABS(b)))
END FUNCTION Near

! True if algo has the coefficients and the zero flags of old. The
! entry 4 of the history is the unknown: it has no coefficient in rhs
! and in the guess.
FUNCTION SameAsOld(algo, old) RESULT(ans)
  TYPE(SingleSolveSDAlgorithm2_), INTENT(IN) :: algo
  TYPE(SDAlgorithm2_), INTENT(IN) :: old
  LOGICAL(LGT) :: ans

  ans = Near(algo%tanmat(:, 1), old%tanmat) &
        .AND. Near(algo%rhs(:, 1, 1), old%rhs_u1) &
        .AND. Near(algo%rhs(:, 2, 1), old%rhs_v1) &
        .AND. Near(algo%rhs(:, 3, 1), old%rhs_a1) &
        .AND. ALL(algo%rhs_zero(:, 4, 1)) &
        .AND. Near([algo%rhs_f1(1), algo%rhs_f2(1)], &
                   [old%rhs_f1, old%rhs_f2]) &
        .AND. Near(algo%dis, old%dis) &
        .AND. Near(algo%vel, old%vel) &
        .AND. Near(algo%acc, old%acc) &
        .AND. Near(algo%initialGuess(1:3, 1), old%initialGuess) &
        .AND. algo%initialGuess_zero(4, 1) &
        .AND. Near(algo%forceTime, [old%forceTime])

  ans = ans .AND. ALL(algo%tanmat_zero(:, 1) .EQV. old%tanmat_zero) &
        .AND. ALL(algo%rhs_zero(:, 1, 1) .EQV. old%rhs_u1_zero) &
        .AND. ALL(algo%rhs_zero(:, 2, 1) .EQV. old%rhs_v1_zero) &
        .AND. ALL(algo%rhs_zero(:, 3, 1) .EQV. old%rhs_a1_zero) &
        .AND. ALL(algo%dis_zero .EQV. old%dis_zero) &
        .AND. ALL(algo%vel_zero .EQV. old%vel_zero) &
        .AND. ALL(algo%acc_zero .EQV. old%acc_zero) &
        .AND. ALL(algo%initialGuess_zero(1:3, 1) .EQV. &
                  old%initialGuess_zero)
END FUNCTION SameAsOld

END PROGRAM main
