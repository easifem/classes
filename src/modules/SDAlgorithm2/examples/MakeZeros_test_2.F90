!> author: Shion Shimizu
! date: 2027-01-02
! summary: MakeZeros of SDAlgorithm2_ flags only zero coefficients
!
! The coefficients contain powers of dt. For a small dt a coefficient is
! small but not zero, and MakeZeros must not flag it (#1980).
!
!- Test 1: Newmark-beta (beta = 1/4, gamma = 1/2) in the a-form with
!  dt = 1e-5. `tanmat(3) = beta dt^2` and `dis(3) = dt^2 (1/2 - beta)`
!  are 2.5e-11. No flag of tanmat and dis is set.
!- Test 2: the same method in the u-form. The zero coefficients of the
!  u-form are exact, so `dis_zero = [T, T, T, F]` and `vel_zero(3)` is
!  true.
!- Test 3: HHT-alpha (alpha = -0.3) in the u-form with dt = 1e-9.
!  `vel(3) = dt (1 - gamma / (2 beta))` is about 5e-11, and it is not
!  flagged.
!- In each test every flag is true exactly where its coefficient is
!  zero.

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: LGT
USE SDAlgorithm2_Class, ONLY: SDAlgorithm2_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(SDAlgorithm2_) :: obj

! Test 1: a-form, small dt
CALL obj%NewmarkBetaMethod(beta=0.25_DFP, gamma=0.5_DFP, FORM="A")
CALL obj%Initiate(dt=1.0E-5_DFP)
CALL OK(ABS(obj%dis(3)) .LT. 1.0E-10_DFP .AND. &
        ABS(obj%dis(3)) .GT. 0.0_DFP, "a-form: 0 < |dis(3)| < 1e-10")
CALL OK(.NOT. ANY(obj%dis_zero), "a-form: no flag of dis")
CALL OK(.NOT. ANY(obj%tanmat_zero), "a-form: no flag of tanmat")
CALL OK(AllAgree(obj), "a-form: flags agree with the zeros")

! Test 2: u-form, small dt
CALL obj%NewmarkBetaMethod(beta=0.25_DFP, gamma=0.5_DFP, FORM="U")
CALL obj%Initiate(dt=1.0E-5_DFP)
CALL OK(ALL(obj%dis_zero .EQV. [.TRUE., .TRUE., .TRUE., .FALSE.]), &
        "u-form: dis_zero = [T, T, T, F]")
CALL OK(obj%vel_zero(3), "u-form: vel(3) = 0 is flagged")
CALL OK(AllAgree(obj), "u-form: flags agree with the zeros")

! Test 3: u-form, a small coefficient that is not zero
CALL obj%HHTAlphaMethod(alpha=-0.3_DFP, FORM="U")
CALL obj%Initiate(dt=1.0E-9_DFP)
CALL OK(ABS(obj%vel(3)) .LT. 1.0E-10_DFP .AND. &
        ABS(obj%vel(3)) .GT. 0.0_DFP, "HHT u-form: 0 < |vel(3)| < 1e-10")
CALL OK(.NOT. obj%vel_zero(3), "HHT u-form: vel(3) is not flagged")
CALL OK(AllAgree(obj), "HHT u-form: flags agree with the zeros")

CONTAINS

! True if every flag of algo is set exactly where its coefficient is 0
FUNCTION AllAgree(algo) RESULT(ans)
  TYPE(SDAlgorithm2_), INTENT(IN) :: algo
  LOGICAL(LGT) :: ans

  ans = Agree(algo%tanmat, algo%tanmat_zero) &
        .AND. Agree(algo%rhs_u1, algo%rhs_u1_zero) &
        .AND. Agree(algo%rhs_v1, algo%rhs_v1_zero) &
        .AND. Agree(algo%rhs_a1, algo%rhs_a1_zero) &
        .AND. Agree([algo%rhs_f1], [algo%rhs_f1_zero]) &
        .AND. Agree([algo%rhs_f2], [algo%rhs_f2_zero]) &
        .AND. Agree(algo%dis, algo%dis_zero) &
        .AND. Agree(algo%vel, algo%vel_zero) &
        .AND. Agree(algo%acc, algo%acc_zero) &
        .AND. Agree(algo%initialGuess, algo%initialGuess_zero)
END FUNCTION AllAgree

! True if flag is set exactly where a is zero
FUNCTION Agree(a, flag) RESULT(ans)
  REAL(DFP), INTENT(IN) :: a(:)
  LOGICAL(LGT), INTENT(IN) :: flag(:)
  LOGICAL(LGT) :: ans

  ans = ALL(flag .EQV. (ABS(a) .LT. TINY(1.0_DFP)))
END FUNCTION Agree

END PROGRAM main
