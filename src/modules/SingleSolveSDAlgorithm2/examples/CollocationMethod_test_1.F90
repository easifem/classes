!> author: Shion Shimizu
! date: 2026-12-26
! summary: CollocationMethod of SingleSolveSDAlgorithm2_ gives the
!   coefficients of SDAlgorithm2_
!
! For each form ("U", "A") and each force evaluation ("I", "E"), the
! coefficients after Initiate(dt) are those of SDAlgorithm2_ with the
! same parameters.
!
!- Test 1: the defaults beta = 1/6, gamma = 1/2, theta = 1.4 (Wilson
!  theta).
!- Test 2: beta = 1/4, gamma = 1/2, theta = 1.2.
!- Test 3: the unknown and the force belong to tn + theta dt.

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
    CALL obj%CollocationMethod(FORM=forms(ii))
    CALL old%CollocationMethod(FORM=forms(ii))
    CALL obj%Initiate(dt)
    CALL old%Initiate(dt)
    CALL OK(SameAsOld(obj, old), "defaults, form "//forms(ii)// &
            ", force "//fevals(jj)//": same as SDAlgorithm2_")
  END DO
END DO

! Test 2: beta = 1/4, gamma = 1/2, theta = 1.2
DO ii = 1, 2
  DO jj = 1, 2
    CALL obj%SetForceEvaluation(fevals(jj))
    CALL old%SetForceEvaluation(fevals(jj))
    CALL obj%CollocationMethod(beta=0.25_DFP, gamma=0.5_DFP, &
                               theta=1.2_DFP, FORM=forms(ii))
    CALL old%CollocationMethod(beta=0.25_DFP, gamma=0.5_DFP, &
                               theta=1.2_DFP, FORM=forms(ii))
    CALL obj%Initiate(dt)
    CALL old%Initiate(dt)
    CALL OK(SameAsOld(obj, old), "theta = 1.2, form "//forms(ii)// &
            ", force "//fevals(jj)//": same as SDAlgorithm2_")
  END DO
END DO

! Test 3: times of the unknown and of the force
CALL OK(TRIM(obj%name) .EQ. "COLL", "name = COLL")
CALL OK(ABS(obj%GetSubstepTime(2.0_DFP, 1) - 2.12_DFP) .LT. tol, &
        "the unknown belongs to tn + theta dt")
CALL OK(ABS(obj%GetForceTime(2.0_DFP, 1) - 2.12_DFP) .LT. tol, &
        "the force belongs to tn + theta dt")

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
