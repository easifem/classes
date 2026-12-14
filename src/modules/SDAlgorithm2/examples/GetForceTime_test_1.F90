!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: GetForceTime of SDAlgorithm2_
!
! GetForceTime(t) returns t + forceTime * dt. With dt = 0.2 and t = 1:
!
!- Newmark-beta: forceTime = 1, the force time is 1.2.
!- HHT-alpha with alpha = -0.25: forceTime = 1 - alphaF = 0.75, 1.15.
!- generalized-alpha with rhoInf = 1: alphaF = 1/2, 1.1.
!- collocation with theta = 1.5: forceTime = 1.5, 1.3.
!
! The force time does not depend on the form or on the force
! evaluation option.

PROGRAM main
USE GlobalData, ONLY: DFP
USE SDAlgorithm2_Class, ONLY: SDAlgorithm2_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP, h = 0.2_DFP, t = 1.0_DFP
TYPE(SDAlgorithm2_) :: obj

! Test 1: Newmark-beta
BLOCK
  CALL obj%NewmarkBetaMethod()
  CALL obj%Initiate(dt=h)
  CALL OK(ABS(obj%GetForceTime(t) - 1.2_DFP) .LT. tol, "Newmark: 1.2")
END BLOCK

! Test 2: HHT-alpha
BLOCK
  CALL obj%HHTAlphaMethod(alpha=-0.25_DFP)
  CALL obj%Initiate(dt=h)
  CALL OK(ABS(obj%GetForceTime(t) - 1.15_DFP) .LT. tol, "HHT: 1.15")
END BLOCK

! Test 3: generalized-alpha, rhoInf = 1
BLOCK
  CALL obj%GeneralizedAlphaMethod(rhoInf=1.0_DFP)
  CALL obj%Initiate(dt=h)
  CALL OK(ABS(obj%GetForceTime(t) - 1.1_DFP) .LT. tol, &
          "generalized-alpha: 1.1")
END BLOCK

! Test 4: collocation, theta = 1.5
BLOCK
  CALL obj%CollocationMethod(theta=1.5_DFP)
  CALL obj%Initiate(dt=h)
  CALL OK(ABS(obj%GetForceTime(t) - 1.3_DFP) .LT. tol, &
          "collocation: 1.3")
END BLOCK

! Test 5: the a-form and the evaluate option give the same force time
BLOCK
  CALL obj%SetForm("A")
  CALL obj%SetForceEvaluation("evaluate")
  CALL obj%Initiate(dt=h)
  CALL OK(ABS(obj%GetForceTime(t) - 1.3_DFP) .LT. tol, &
          "collocation, a-form, evaluate: 1.3")
END BLOCK

END PROGRAM main
