!> author: Vikas Sharma, Ph. D.
! date: 2026-12-05
! summary: Deallocate of SDAlgorithm2_
!
! Deallocate resets the parameters to the defaults of the Newmark-beta
! method, sets the coefficients to zero and marks the object as not
! initiated.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE SDAlgorithm2_Class, ONLY: SDAlgorithm2_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
TYPE(SDAlgorithm2_) :: obj

CALL e%SetQuietMode(math%yes)

CALL obj%GeneralizedAlphaMethod(rhoInf=0.5_DFP, form="A")
CALL obj%SetForceEvaluation("evaluate")
CALL obj%Initiate(dt=0.1_DFP)
CALL obj%DEALLOCATE()

! Test 1: the object is not initiated
BLOCK
  CALL OK(.NOT. obj%IsInitiated(), "not initiated")
END BLOCK

! Test 2: the parameters are the Newmark defaults
BLOCK
  CALL OK(obj%name .EQ. "NEWM", "name = NEWM")
  CALL OK(obj%GetForm() .EQ. "U", "form = U")
  CALL OK(obj%GetForceEvaluation() .EQ. "I", "forceEvaluation = I")
  CALL OK(ABS(obj%alphaM) .LT. tol .AND. ABS(obj%alphaF) .LT. tol, &
          "alphaM = alphaF = 0")
  CALL OK(ABS(obj%beta - 0.25_DFP) .LT. tol, "beta = 0.25")
  CALL OK(ABS(obj%gamma - 0.5_DFP) .LT. tol, "gamma = 0.5")
  CALL OK(ABS(obj%dt) .LT. tol, "dt = 0")
  CALL OK(ABS(obj%forceTime - 1.0_DFP) .LT. tol, "forceTime = 1")
END BLOCK

! Test 3: the coefficients are zero and all flags are true
BLOCK
  CALL OK(ALL(ABS(obj%tanmat) .LT. tol) .AND. ALL(obj%tanmat_zero), &
          "tanmat")
  CALL OK(ALL(ABS(obj%dis) .LT. tol) .AND. ALL(obj%dis_zero), "dis")
  CALL OK(ALL(ABS(obj%vel) .LT. tol) .AND. ALL(obj%vel_zero), "vel")
  CALL OK(ALL(ABS(obj%acc) .LT. tol) .AND. ALL(obj%acc_zero), "acc")
  CALL OK(obj%rhs_f1_zero .AND. obj%rhs_f2_zero, "rhs_f flags")
END BLOCK

! Test 4: the object can be used again
BLOCK
  CALL obj%NewmarkBetaMethod()
  CALL obj%Initiate(dt=0.1_DFP)
  CALL OK(ABS(obj%tanmat(1) - 400.0_DFP) .LT. tol, "tanmat(1) = 400")
END BLOCK

END PROGRAM main
