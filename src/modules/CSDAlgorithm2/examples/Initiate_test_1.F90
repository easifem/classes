!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing Initiate, IsInitiated and MakeZeros of CSDAlgorithm2_
!
! Initiate computes the coefficients for a time step size. The test
! checks that the coefficients scale with dt, that switching the form
! leaves no stale coefficients, that the shapes follow the number of
! substeps, and that MakeZeros sets the zero flags.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE CSDAlgorithm2_Class, ONLY: CSDAlgorithm2_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
TYPE(CSDAlgorithm2_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: IsInitiated is false after a method routine, true after
! Initiate
BLOCK
  CALL obj%NewmarkBetaMethod(beta=0.25_DFP, gamma=0.5_DFP)
  CALL OK(.NOT. obj%IsInitiated(), "not initiated after the method")
  CALL obj%Initiate(dt=0.1_DFP)
  CALL OK(obj%IsInitiated(), "initiated after Initiate")
END BLOCK

! Test 2: the u-form tangent matrix of Newmark-beta is
! (1/(beta dt^2), gamma/(beta dt), 1), so it changes with dt
BLOCK
  CALL OK(ALL(ABS(obj%tanmat(:, 1) - [400.0_DFP, 20.0_DFP, 1.0_DFP]) &
              .LT. tol), "tanmat, dt = 0.1")
  CALL obj%Initiate(dt=0.2_DFP)
  CALL OK(ALL(ABS(obj%tanmat(:, 1) - [100.0_DFP, 10.0_DFP, 1.0_DFP]) &
              .LT. tol), "tanmat, dt = 0.2")
  CALL OK(ABS(obj%dt - 0.2_DFP) .LT. tol, "dt is stored")
END BLOCK

! Test 3: after switching to the a-form, the M terms of the u-form are
! gone from the right-hand side
BLOCK
  CALL obj%SetForm("A")
  CALL obj%Initiate(dt=0.1_DFP)
  CALL OK(ALL(ABS(obj%tanmat(:, 1) - [1.0_DFP, 0.05_DFP, 0.0025_DFP]) &
              .LT. tol), "a-form tanmat = (1, gamma dt, beta dt^2)")
  CALL OK(ALL(ABS(obj%rhs(1, :, 1)) .LT. tol), &
          "a-form has no M terms in the rhs")
  CALL OK(ABS(obj%initialGuess(3, 1) - 1.0_DFP) .LT. tol, &
          "a-form initial guess is An")
END BLOCK

! Test 4: MakeZeros, called by Initiate, flags the zero coefficients
BLOCK
  CALL OK(.NOT. ANY(obj%tanmat_zero), "tanmat has no zero")
  CALL OK(ALL(obj%rhs_zero(1, :, 1)), "rhs of M is zero")
  CALL OK(.NOT. obj%rhs_zero(3, 1, 1), "rhs of K times Un is not zero")
  CALL OK(ALL(obj%acc_zero(1:3)), "acc of Un, Vn, An is zero")
  CALL OK(.NOT. obj%acc_zero(4), "acc of sol_1 is not zero")
  obj%acc(1) = 2.0_DFP
  CALL obj%MakeZeros()
  CALL OK(.NOT. obj%acc_zero(1), "MakeZeros follows a changed value")
END BLOCK

! Test 5: the shapes follow the number of substeps, and Initiate sets
! the current substep to 1
BLOCK
  CALL obj%BatheMethod()
  CALL obj%Initiate(dt=0.1_DFP)
  CALL OK(SIZE(obj%rhs, 2) .EQ. 5 .AND. SIZE(obj%rhs, 3) .EQ. 2, &
          "Bathe: rhs has shape (3, 5, 2)")
  CALL obj%UpdateCurrentSubstep()
  CALL obj%Initiate(dt=0.1_DFP)
  CALL OK(obj%GetCurrentSubstep() .EQ. 1, &
          "Initiate sets the current substep to 1")
  CALL obj%NewmarkBetaMethod()
  CALL obj%Initiate(dt=0.1_DFP)
  CALL OK(SIZE(obj%rhs, 2) .EQ. 4 .AND. SIZE(obj%rhs, 3) .EQ. 1, &
          "Newmark: rhs has shape (3, 4, 1)")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
