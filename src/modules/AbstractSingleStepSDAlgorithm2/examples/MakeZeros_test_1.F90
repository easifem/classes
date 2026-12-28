!> author: Shion Shimizu
! date: 2026-12-26
! summary: MakeZeros of AbstractSingleStepSDAlgorithm2_, through
!   SingleSolveSDAlgorithm2_
!
!- Test 1: Newmark-beta in the a-form with dt = 1e-6. The coefficients
!  gamma dt and beta dt^2 of tanmat are small but not zero, so they are
!  not flagged. The coefficient of M times Un is zero and flagged, and
!  the unknown has no coefficient in rhs.
!- Test 2: MakeZeros updates the flags after a coefficient changes.

PROGRAM main
USE GlobalData, ONLY: DFP
USE SingleSolveSDAlgorithm2_Class, ONLY: SingleSolveSDAlgorithm2_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(SingleSolveSDAlgorithm2_) :: obj

! Test 1: small coefficients are not zero
CALL obj%NewmarkBetaMethod(FORM="A")
CALL obj%Initiate(1.0E-6_DFP)
CALL OK(.NOT. ANY(obj%tanmat_zero(:, 1)), &
        "tanmat = (1, gamma dt, beta dt^2): no zero flag")
CALL OK(obj%rhs_zero(1, 1, 1), "coefficient of M Un: zero")
CALL OK(.NOT. obj%rhs_zero(3, 1, 1), "coefficient of K Un: not zero")
CALL OK(ALL(obj%rhs_zero(:, 4, 1)), "unknown: no coefficient in rhs")
CALL OK(obj%acc_zero(3) .AND. .NOT. obj%acc_zero(4), &
        "acc = A(n+1): flags")

! Test 2: the flags follow the coefficients
obj%tanmat(2, 1) = 0.0_DFP
CALL OK(.NOT. obj%tanmat_zero(2, 1), "before MakeZeros: old flag")
CALL obj%MakeZeros()
CALL OK(obj%tanmat_zero(2, 1), "after MakeZeros: zero flag")

END PROGRAM main
