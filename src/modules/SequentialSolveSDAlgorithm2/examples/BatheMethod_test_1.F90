!> author: Shion Shimizu
! date: 2026-12-26
! summary: BatheMethod of SequentialSolveSDAlgorithm2_ gives the
!   coefficients of CSDAlgorithm2_
!
! For each variant, each form ("U", "A") and each force evaluation
! ("I", "E"), the coefficients after Initiate(dt) are those of
! CSDAlgorithm2_ with the same parameters: tanmat, rhs, rhs_f1, rhs_f2,
! dis, vel, acc, forceTime, substepTime and their zero flags. In the
! a-form the guess is also the same; the guess of the u-form differs
! (see BatheMethod_test_2).
!
!- Test 1: gamma-Bathe with the default splitting ratio 0.5.
!- Test 2: gamma-Bathe with the splitting ratio 0.6.
!- Test 3: rho-infinity-Bathe, rhoInf = 0.5, splitting ratio 0.6.
!- Test 4: beta1/beta2-Bathe, beta1 = 0.4, beta2 = 0.7, splitting ratio
!  1.2, so the first substep ends after t(n+1).

PROGRAM main
USE CSDAlgorithm2_Class, ONLY: CSDAlgorithm2_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE SequentialSolveSDAlgorithm2_Class, ONLY: SequentialSolveSDAlgorithm2_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP), PARAMETER :: dt = 0.1_DFP
CHARACTER(1), PARAMETER :: forms(2) = ["U", "A"]
CHARACTER(1), PARAMETER :: fevals(2) = ["I", "E"]
TYPE(SequentialSolveSDAlgorithm2_) :: obj
TYPE(CSDAlgorithm2_) :: old
INTEGER(I4B) :: ii, jj

DO ii = 1, 2
  DO jj = 1, 2
    ! Test 1: gamma-Bathe, defaults
    CALL obj%BatheMethod(FORM=forms(ii))
    CALL old%BatheMethod(form=forms(ii))
    CALL Check("gamma-Bathe, s = 0.5")

    ! Test 2: gamma-Bathe, s = 0.6
    CALL obj%BatheMethod(splittingRatio=0.6_DFP, FORM=forms(ii))
    CALL old%BatheMethod(splittingRatio=0.6_DFP, form=forms(ii))
    CALL Check("gamma-Bathe, s = 0.6")

    ! Test 3: rho-infinity-Bathe
    CALL obj%BatheMethod(splittingRatio=0.6_DFP, rhoInf=0.5_DFP, &
                         FORM=forms(ii))
    CALL old%BatheMethod(splittingRatio=0.6_DFP, rhoInf=0.5_DFP, &
                         form=forms(ii))
    CALL Check("rho-infinity-Bathe")

    ! Test 4: beta1/beta2-Bathe
    CALL obj%BatheMethod(splittingRatio=1.2_DFP, beta1=0.4_DFP, &
                         beta2=0.7_DFP, FORM=forms(ii))
    CALL old%BatheMethod(splittingRatio=1.2_DFP, beta1=0.4_DFP, &
                         beta2=0.7_DFP, form=forms(ii))
    CALL Check("beta1/beta2-Bathe, s = 1.2")
  END DO
END DO

CONTAINS

! Sets the force evaluation of the loop, initiates both objects and
! compares them. The method routine of CSDAlgorithm2_ resets its force
! evaluation, so it is set after the method routines.
SUBROUTINE Check(msg)
  CHARACTER(*), INTENT(IN) :: msg

  CALL obj%SetForceEvaluation(fevals(jj))
  CALL old%SetForceEvaluation(fevals(jj))
  CALL obj%Initiate(dt)
  CALL old%Initiate(dt)
  CALL OK(SameAsOld(obj, old), msg//", form "//forms(ii)//", force "// &
          fevals(jj)//": same as CSDAlgorithm2_")
END SUBROUTINE Check

! True if a and b agree within the relative tolerance tol
FUNCTION Near(a, b) RESULT(ans)
  REAL(DFP), INTENT(IN) :: a(:)
  REAL(DFP), INTENT(IN) :: b(:)
  LOGICAL(LGT) :: ans

  ans = ALL(ABS(a - b) .LE. tol * MAX(1.0_DFP, ABS(b)))
END FUNCTION Near

! True if algo has the coefficients and the zero flags of old
FUNCTION SameAsOld(algo, old) RESULT(ans)
  TYPE(SequentialSolveSDAlgorithm2_), INTENT(IN) :: algo
  TYPE(CSDAlgorithm2_), INTENT(IN) :: old
  LOGICAL(LGT) :: ans

  ans = algo%GetTotalSubstep() .EQ. old%GetTotalSubstep() &
        .AND. Near(PACK(algo%tanmat, .TRUE.), PACK(old%tanmat, .TRUE.)) &
        .AND. Near(PACK(algo%rhs, .TRUE.), PACK(old%rhs, .TRUE.)) &
        .AND. Near(algo%rhs_f1, old%rhs_f1) &
        .AND. Near(algo%rhs_f2, old%rhs_f2) &
        .AND. Near(algo%dis, old%dis) &
        .AND. Near(algo%vel, old%vel) &
        .AND. Near(algo%acc, old%acc) &
        .AND. Near(algo%forceTime, old%forceTime) &
        .AND. Near(algo%substepTime, old%substepTime)

  ans = ans .AND. ALL(algo%tanmat_zero .EQV. old%tanmat_zero) &
        .AND. ALL(algo%rhs_zero .EQV. old%rhs_zero) &
        .AND. ALL(algo%dis_zero .EQV. old%dis_zero) &
        .AND. ALL(algo%vel_zero .EQV. old%vel_zero) &
        .AND. ALL(algo%acc_zero .EQV. old%acc_zero)

  IF (algo%GetForm() .EQ. "A") THEN
    ans = ans .AND. Near(PACK(algo%initialGuess, .TRUE.), &
                         PACK(old%initialGuess, .TRUE.)) &
          .AND. ALL(algo%initialGuess_zero .EQV. old%initialGuess_zero)
  END IF
END FUNCTION SameAsOld

END PROGRAM main
