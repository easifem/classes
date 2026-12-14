!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing GetSubstepTime and GetForceTime of CSDAlgorithm2_
!
! GetSubstepTime returns tn + substepTime(k) dt and GetForceTime returns
! tn + forceTime(k) dt, where dt is the step size of the last Initiate.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE CSDAlgorithm2_Class, ONLY: CSDAlgorithm2_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP, tn = 2.0_DFP
TYPE(CSDAlgorithm2_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: Bathe method, splittingRatio = 0.6, dt = 0.1
BLOCK
  CALL obj%BatheMethod(splittingRatio=0.6_DFP)
  CALL obj%Initiate(dt=0.1_DFP)
  CALL OK(ABS(obj%GetSubstepTime(tn, 1) - 2.06_DFP) .LT. tol, &
          "Bathe: end of substep 1 is tn + 0.6 dt")
  CALL OK(ABS(obj%GetSubstepTime(tn, 2) - 2.1_DFP) .LT. tol, &
          "Bathe: end of substep 2 is tn + dt")
  CALL OK(ABS(obj%GetForceTime(tn, 1) - 2.06_DFP) .LT. tol, &
          "Bathe: force time of substep 1")
  CALL OK(ABS(obj%GetForceTime(tn, 2) - 2.1_DFP) .LT. tol, &
          "Bathe: force time of substep 2")
END BLOCK

! Test 2: the times follow the dt of the last Initiate
BLOCK
  CALL obj%Initiate(dt=0.2_DFP)
  CALL OK(ABS(obj%GetSubstepTime(tn, 1) - 2.12_DFP) .LT. tol, &
          "Bathe: end of substep 1 with dt = 0.2")
END BLOCK

! Test 3: Newmark-beta method has one substep that ends at t(n+1)
BLOCK
  CALL obj%NewmarkBetaMethod()
  CALL obj%Initiate(dt=0.1_DFP)
  CALL OK(ABS(obj%GetSubstepTime(tn, 1) - 2.1_DFP) .LT. tol, &
          "Newmark: end of the substep is tn + dt")
  CALL OK(ABS(obj%GetForceTime(tn, 1) - 2.1_DFP) .LT. tol, &
          "Newmark: force time is tn + dt")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
