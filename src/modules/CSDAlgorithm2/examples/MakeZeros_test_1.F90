!> author: Shion Shimizu
! date: 2027-01-02
! summary: MakeZeros of CSDAlgorithm2_ flags only zero coefficients
!
! The coefficients contain powers of dt. For a small dt a coefficient is
! small but not zero, and MakeZeros must not flag it (#1980).
!
!- Test 1: the Bathe method in the a-form with dt = 1e-5. The stiffness
!  entries of tanmat are of the order of dt^2, below 1e-10. No flag of
!  tanmat is set.
!- Test 2: the Bathe method in the u-form with dt = 1e-5. The zero
!  coefficients of the u-form are exact and stay flagged.
!- Test 3: Newmark-beta (beta = 1/4, gamma = 1/2) in the a-form with
!  dt = 1e-5. `dis(3) = dt^2 (1/2 - beta)` is not flagged.
!- In each test every flag is true exactly where its coefficient is
!  zero.

PROGRAM main
USE CSDAlgorithm2_Class, ONLY: CSDAlgorithm2_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(CSDAlgorithm2_) :: obj

! Test 1: Bathe, a-form, small dt
CALL obj%BatheMethod(form="A")
CALL obj%Initiate(dt=1.0E-5_DFP)
CALL OK(ALL(ABS(obj%tanmat(3, :)) .LT. 1.0E-10_DFP) .AND. &
        ALL(ABS(obj%tanmat(3, :)) .GT. 0.0_DFP), &
        "Bathe a-form: 0 < |tanmat(3, :)| < 1e-10")
CALL OK(.NOT. ANY(obj%tanmat_zero), "Bathe a-form: no flag of tanmat")
CALL OK(AllAgree(obj), "Bathe a-form: flags agree with the zeros")

! Test 2: Bathe, u-form, small dt
CALL obj%BatheMethod(form="U")
CALL obj%Initiate(dt=1.0E-5_DFP)
CALL OK(ANY(obj%dis_zero), "Bathe u-form: exact zeros of dis are flagged")
CALL OK(AllAgree(obj), "Bathe u-form: flags agree with the zeros")

! Test 3: Newmark-beta, a-form, small dt
CALL obj%NewmarkBetaMethod(beta=0.25_DFP, gamma=0.5_DFP, form="A")
CALL obj%Initiate(dt=1.0E-5_DFP)
CALL OK(ABS(obj%dis(3)) .LT. 1.0E-10_DFP .AND. &
        ABS(obj%dis(3)) .GT. 0.0_DFP, &
        "Newmark a-form: 0 < |dis(3)| < 1e-10")
CALL OK(.NOT. obj%dis_zero(3), "Newmark a-form: dis(3) is not flagged")
CALL OK(AllAgree(obj), "Newmark a-form: flags agree with the zeros")

CONTAINS

! True if every flag of algo is set exactly where its coefficient is 0
FUNCTION AllAgree(algo) RESULT(ans)
  TYPE(CSDAlgorithm2_), INTENT(IN) :: algo
  LOGICAL(LGT) :: ans

  ans = Agree(RESHAPE(algo%tanmat, [SIZE(algo%tanmat)]), &
              RESHAPE(algo%tanmat_zero, [SIZE(algo%tanmat_zero)])) &
        .AND. Agree(RESHAPE(algo%rhs, [SIZE(algo%rhs)]), &
                    RESHAPE(algo%rhs_zero, [SIZE(algo%rhs_zero)])) &
        .AND. Agree(algo%rhs_f1, algo%rhs_f1_zero) &
        .AND. Agree(algo%rhs_f2, algo%rhs_f2_zero) &
        .AND. Agree(algo%dis, algo%dis_zero) &
        .AND. Agree(algo%vel, algo%vel_zero) &
        .AND. Agree(algo%acc, algo%acc_zero) &
        .AND. Agree(RESHAPE(algo%initialGuess, &
                            [SIZE(algo%initialGuess)]), &
                    RESHAPE(algo%initialGuess_zero, &
                            [SIZE(algo%initialGuess_zero)]))
END FUNCTION AllAgree

! True if flag is set exactly where a is zero
FUNCTION Agree(a, flag) RESULT(ans)
  REAL(DFP), INTENT(IN) :: a(:)
  LOGICAL(LGT), INTENT(IN) :: flag(:)
  LOGICAL(LGT) :: ans

  ans = ALL(flag .EQV. (ABS(a) .LT. TINY(1.0_DFP)))
END FUNCTION Agree

END PROGRAM main
