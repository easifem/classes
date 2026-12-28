!> author: Shion Shimizu
! date: 2026-12-26
! summary: Order of accuracy of the Runge-Kutta presets and of Bathe
!
! A kernel solves the substeps of u'' + c u' + k u = F(t) with the
! exact solution u = sin(2t) + cos(t), so
! F = 3 cos(t) + 0.8 cos(2t) - 0.4 sin(t) for c = 0.4 and k = 4. The
! force is evaluated at the force time of each substep. Halving dt
! divides the error of u at t = 1 by about 2^p.
!
!- Test 1: SDIRK2, TRBDF2 and gamma-Bathe have order 2, SDIRK3 order 3,
!  in the a-form.
!- Test 2: RK4 has order 4 in the a-form.
!- Test 3: the u-form gives the same steps as the a-form for SDIRK2,
!  SDIRK3, TRBDF2 and gamma-Bathe.

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE SequentialSolveSDAlgorithm2_Class, ONLY: SequentialSolveSDAlgorithm2_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: mck(3) = [1.0_DFP, 0.4_DFP, 4.0_DFP]
!! mass, damping and stiffness

! Test 1 and 2: order in the a-form
CALL OK(IsOrder("SDIRK2", 2.0_DFP), "SDIRK2: order 2")
CALL OK(IsOrder("SDIRK3", 3.0_DFP), "SDIRK3: order 3")
CALL OK(IsOrder("TRBDF2", 2.0_DFP), "TRBDF2: order 2")
CALL OK(IsOrder("BATHE", 2.0_DFP), "gamma-Bathe: order 2")
CALL OK(IsOrder("RK4", 4.0_DFP), "RK4: order 4")

! Test 3: both forms give the same steps
CALL OK(SameForms("SDIRK2"), "SDIRK2: same steps in both forms")
CALL OK(SameForms("SDIRK3"), "SDIRK3: same steps in both forms")
CALL OK(SameForms("TRBDF2"), "TRBDF2: same steps in both forms")
CALL OK(SameForms("BATHE"), "gamma-Bathe: same steps in both forms")

CONTAINS

! Chooses the method name in the form aform, force evaluated
SUBROUTINE Choose(algo, name, aform)
  TYPE(SequentialSolveSDAlgorithm2_), INTENT(INOUT) :: algo
  CHARACTER(*), INTENT(IN) :: name
  CHARACTER(*), INTENT(IN) :: aform

  IF (name .EQ. "BATHE") THEN
    CALL algo%BatheMethod(FORM=aform)
  ELSE
    CALL algo%RungeKuttaMethod(name, FORM=aform)
  END IF
  CALL algo%SetForceEvaluation("evaluate")
END SUBROUTINE Choose

! True if the observed order with 40 and 80 steps is p within 0.2
FUNCTION IsOrder(name, p) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: name
  REAL(DFP), INTENT(IN) :: p
  LOGICAL(LGT) :: ans

  TYPE(SequentialSolveSDAlgorithm2_) :: algo
  REAL(DFP) :: err1, err2, x(3)

  CALL Choose(algo, name, "A")
  x = Integrate(algo, 40)
  err1 = ABS(x(1) - Exact(1.0_DFP))
  x = Integrate(algo, 80)
  err2 = ABS(x(1) - Exact(1.0_DFP))
  ans = ABS(LOG(err1 / err2) / LOG(2.0_DFP) - p) .LT. 0.2_DFP
END FUNCTION IsOrder

! True if the u-form and the a-form give the same state at t = 1
FUNCTION SameForms(name) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: name
  LOGICAL(LGT) :: ans

  TYPE(SequentialSolveSDAlgorithm2_) :: ualgo, aalgo
  REAL(DFP) :: xu(3), xa(3)

  CALL Choose(ualgo, name, "U")
  CALL Choose(aalgo, name, "A")
  xu = Integrate(ualgo, 20)
  xa = Integrate(aalgo, 20)
  ans = ALL(ABS(xu - xa) .LT. 1.0E-10_DFP)
END FUNCTION SameForms

! State (u, v, a) at t = 1 after nstep steps
FUNCTION Integrate(algo, nstep) RESULT(ans)
  TYPE(SequentialSolveSDAlgorithm2_), INTENT(INOUT) :: algo
  INTEGER(I4B), INTENT(IN) :: nstep
  REAL(DFP) :: ans(3)

  REAL(DFP) :: dt
  INTEGER(I4B) :: n

  dt = 1.0_DFP / REAL(nstep, DFP)
  CALL algo%Initiate(dt)
  ans = [1.0_DFP, 2.0_DFP, -1.0_DFP]
  DO n = 1, nstep
    ans = OneStep(algo, REAL(n - 1, DFP) * dt, ans)
  END DO
END FUNCTION Integrate

! One step from tn as a kernel does it; x = (u, v, a)
FUNCTION OneStep(algo, tn, x) RESULT(ans)
  TYPE(SequentialSolveSDAlgorithm2_), INTENT(IN) :: algo
  REAL(DFP), INTENT(IN) :: tn
  REAL(DFP), INTENT(IN) :: x(3)
  REAL(DFP) :: ans(3)

  REAL(DFP) :: y(algo%nhist + algo%totalSubstep), rhs
  INTEGER(I4B) :: ii, jj, kk

  y = 0.0_DFP
  y(1:3) = x
  DO kk = 1, algo%totalSubstep
    ii = algo%nhist + kk
    rhs = algo%rhs_f1(kk) * Force(tn) &
          + algo%rhs_f2(kk) * Force(algo%GetForceTime(tn, kk))
    DO jj = 1, ii - 1
      rhs = rhs + DOT_PRODUCT(algo%rhs(:, jj, kk), mck) * y(jj)
    END DO
    y(ii) = rhs / DOT_PRODUCT(algo%tanmat(:, kk), mck)
  END DO
  ans(1) = DOT_PRODUCT(algo%dis, y)
  ans(2) = DOT_PRODUCT(algo%vel, y)
  ans(3) = DOT_PRODUCT(algo%acc, y)
END FUNCTION OneStep

! Force of the exact solution
FUNCTION Force(t) RESULT(ans)
  REAL(DFP), INTENT(IN) :: t
  REAL(DFP) :: ans

  ans = 3.0_DFP * COS(t) + 0.8_DFP * COS(2.0_DFP * t) - 0.4_DFP * SIN(t)
END FUNCTION Force

! Exact displacement
FUNCTION Exact(t) RESULT(ans)
  REAL(DFP), INTENT(IN) :: t
  REAL(DFP) :: ans

  ans = SIN(2.0_DFP * t) + COS(t)
END FUNCTION Exact

END PROGRAM main
