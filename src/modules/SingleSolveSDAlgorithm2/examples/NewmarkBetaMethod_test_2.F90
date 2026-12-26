!> author: Shion Shimizu
! date: 2026-12-26
! summary: A method routine keeps the form and the force evaluation;
!   DEALLOCATE resets everything
!
!- Test 1: a method routine resets the parameters of an earlier method
!  and its coefficients, but keeps the form and the force evaluation
!  option.
!- Test 2: DEALLOCATE resets the parameters, the form ("U"), the force
!  evaluation ("I") and the name (no method), and deallocates the
!  coefficients.

PROGRAM main
USE GlobalData, ONLY: DFP
USE SingleSolveSDAlgorithm2_Class, ONLY: SingleSolveSDAlgorithm2_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(SingleSolveSDAlgorithm2_) :: obj

! Test 1: the form and the force evaluation are kept
CALL obj%CollocationMethod(theta=1.2_DFP, FORM="A")
CALL obj%SetForceEvaluation("evaluate")
CALL obj%Initiate(0.1_DFP)
CALL obj%NewmarkBetaMethod()

CALL OK(obj%GetForm() .EQ. "A", "form A is kept")
CALL OK(obj%GetForceEvaluation() .EQ. "E", "force evaluation E is kept")
CALL OK(ABS(obj%theta - 1.0_DFP) .LT. tol, "theta is reset to 1")
CALL OK(ABS(obj%beta - 0.25_DFP) .LT. tol, "beta = 1/4")
CALL OK(.NOT. obj%IsInitiated(), "not initiated")
CALL OK(.NOT. ALLOCATED(obj%tanmat), "coefficients deallocated")
CALL OK(obj%GetTotalSubstep() .EQ. 0, "no substep before Initiate")

! Test 2: DEALLOCATE resets everything
CALL obj%GeneralizedAlphaMethod(FORM="A")
CALL obj%Initiate(0.1_DFP)
CALL obj%DEALLOCATE()

CALL OK(LEN_TRIM(obj%name) .EQ. 0, "no method")
CALL OK(obj%GetForm() .EQ. "U", "form U")
CALL OK(obj%GetForceEvaluation() .EQ. "I", "force evaluation I")
CALL OK(ABS(obj%alphaM) .LT. tol .AND. ABS(obj%alphaF) .LT. tol, &
        "alphaM = alphaF = 0")
CALL OK(ABS(obj%beta - 0.25_DFP) .LT. tol .AND. &
        ABS(obj%gamma - 0.5_DFP) .LT. tol .AND. &
        ABS(obj%theta - 1.0_DFP) .LT. tol, &
        "beta = 1/4, gamma = 1/2, theta = 1")
CALL OK(.NOT. obj%IsInitiated(), "not initiated")
CALL OK(.NOT. ALLOCATED(obj%tanmat) .AND. &
        .NOT. ALLOCATED(obj%massWeight), "coefficients deallocated")

END PROGRAM main
