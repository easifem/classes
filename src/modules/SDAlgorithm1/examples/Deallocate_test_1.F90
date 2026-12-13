!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: DEALLOCATE of SDAlgorithm1_
!
! The object is set to the alpha method with alpha = 1, the evaluate
! option and dt = 0.2. DEALLOCATE resets every parameter and coefficient
! to its default value: name ALPH, alpha = 0.5, dt = 0, interpolate,
! forceTime = 1, all coefficients zero and all zero flags true.
!
! AlphaMethod calls DEALLOCATE first, so it also resets the force
! evaluation option to interpolate.

PROGRAM main
USE GlobalData, ONLY: DFP
USE SDAlgorithm1_Class, ONLY: SDAlgorithm1_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
TYPE(SDAlgorithm1_) :: obj

CALL obj%AlphaMethod(alpha=1.0_DFP)
CALL obj%SetForceEvaluation("evaluate")
CALL obj%Initiate(dt=0.2_DFP)

! Test 1: parameters are reset
BLOCK
  CALL obj%DEALLOCATE()
  CALL OK(.NOT. obj%IsInitiated(), "not initiated")
  CALL OK(obj%name .EQ. "ALPH", "name = ALPH")
  CALL OK(ABS(obj%alpha - 0.5_DFP) .LT. tol, "alpha = 0.5")
  CALL OK(ABS(obj%dt) .LT. tol, "dt = 0")
  CALL OK(obj%GetForceEvaluation() .EQ. "I", "interpolate")
  CALL OK(ABS(obj%forceTime - 1.0_DFP) .LT. tol, "forceTime = 1")
END BLOCK

! Test 2: coefficients are zero and all zero flags are true
BLOCK
  CALL OK(ALL(ABS(obj%tanmat) .LT. tol), "tanmat = 0")
  CALL OK(ALL(ABS(obj%rhs_u1) .LT. tol), "rhs_u1 = 0")
  CALL OK(ABS(obj%rhs_f2) .LT. tol, "rhs_f2 = 0")
  CALL OK(ALL(ABS(obj%vel) .LT. tol), "vel = 0")
  CALL OK(ALL(obj%tanmat_zero) .AND. ALL(obj%rhs_u1_zero) .AND. &
          ALL(obj%rhs_v1_zero) .AND. obj%rhs_f1_zero .AND. &
          obj%rhs_f2_zero .AND. ALL(obj%dis_zero) .AND. &
          ALL(obj%vel_zero) .AND. ALL(obj%initialGuess_zero), &
          "all zero flags are true")
END BLOCK

! Test 3: AlphaMethod after SetForceEvaluation resets the option
BLOCK
  CALL obj%SetForceEvaluation("evaluate")
  CALL obj%AlphaMethod(alpha=0.5_DFP)
  CALL OK(obj%GetForceEvaluation() .EQ. "I", &
          "AlphaMethod resets the option to interpolate")
END BLOCK

END PROGRAM main
