!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: Initiate of SDAlgorithm1_ and the order of the alpha method
!
! Initiate(dt) computes the coefficients from alpha and dt.
!
!- Test 1: alpha = 0.75 and h = dt = 0.2 give tanmat = [5, 0.75],
!  rhs_u1 = [5, -0.25], rhs_f = [0.25, 0.75],
!  vel = [-1/(0.75 h), -1/3, 1/(0.75 h)], initialGuess = [1, 0.05] and
!  forceTime = 0.75.
!- Test 2: several steps of u' + k u = 0 with alpha = 0.75 keep
!  v = -k u at every step, because vel is consistent with the balance.
!- Test 3: Crank-Nicolson (alpha = 0.5) is second order. Halving dt
!  divides the error at t = 1 by about 4.
!- Test 4: backward Euler (alpha = 1) is first order. Halving dt
!  divides the error at t = 1 by about 2.

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE SDAlgorithm1_Class, ONLY: SDAlgorithm1_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), PARAMETER :: k = 2.0_DFP
!! stiffness of u' + k u = 0, the mass is 1
TYPE(SDAlgorithm1_) :: obj

! Test 1: coefficients for alpha = 0.75 and dt = 0.2
BLOCK
  REAL(DFP), PARAMETER :: h = 0.2_DFP, a = 0.75_DFP

  CALL obj%AlphaMethod(alpha=a)
  CALL obj%Initiate(dt=h)
  CALL OK(obj%IsInitiated(), "alpha = 0.75: IsInitiated")
  CALL OK(Equal(obj%tanmat, [5.0_DFP, a]), "alpha = 0.75: tanmat")
  CALL OK(Equal(obj%rhs_u1, [5.0_DFP, -0.25_DFP]), &
          "alpha = 0.75: rhs_u1")
  CALL OK(ABS(obj%rhs_f1 - 0.25_DFP) .LT. tol .AND. &
          ABS(obj%rhs_f2 - a) .LT. tol, "alpha = 0.75: rhs_f")
  CALL OK(Equal(obj%vel, [-1.0_DFP / (a * h), -1.0_DFP / 3.0_DFP, &
                          1.0_DFP / (a * h)]), "alpha = 0.75: vel")
  CALL OK(Equal(obj%initialGuess, [1.0_DFP, 0.05_DFP]), &
          "alpha = 0.75: initialGuess")
  CALL OK(ABS(obj%forceTime - a) .LT. tol, "alpha = 0.75: forceTime")
  CALL OK(ABS(obj%dt - h) .LT. tol, "alpha = 0.75: dt")
END BLOCK

! Test 2: v = -k u after every step
BLOCK
  REAL(DFP) :: u, v
  INTEGER(I4B) :: n
  LOGICAL :: isok

  u = 1.0_DFP
  v = -k * u
  isok = .TRUE.
  DO n = 1, 10
    CALL OneStep(obj, u, v)
    isok = isok .AND. (ABS(v + k * u) .LT. tol)
  END DO
  CALL OK(isok, "alpha = 0.75: v = -k u at every step")
END BLOCK

! Test 3: Crank-Nicolson is second order
BLOCK
  REAL(DFP) :: err1, err2, ratio

  CALL obj%AlphaMethod(alpha=0.5_DFP)
  err1 = ErrorAtOne(obj, 10)
  err2 = ErrorAtOne(obj, 20)
  ratio = err1 / err2
  CALL OK(ratio .GT. 3.8_DFP .AND. ratio .LT. 4.2_DFP, &
          "Crank-Nicolson: error ratio about 4")
END BLOCK

! Test 4: backward Euler is first order
BLOCK
  REAL(DFP) :: err1, err2, ratio

  CALL obj%AlphaMethod(alpha=1.0_DFP)
  err1 = ErrorAtOne(obj, 20)
  err2 = ErrorAtOne(obj, 40)
  ratio = err1 / err2
  CALL OK(ratio .GT. 1.8_DFP .AND. ratio .LT. 2.2_DFP, &
          "backward Euler: error ratio about 2")
END BLOCK

CONTAINS

! One step of u' + k u = 0, with the coefficients as a kernel uses them
SUBROUTINE OneStep(algo, u, v)
  TYPE(SDAlgorithm1_), INTENT(IN) :: algo
  REAL(DFP), INTENT(INOUT) :: u, v

  REAL(DFP) :: t, rhs, sol, u1, v1

  t = algo%tanmat(1) + algo%tanmat(2) * k
  rhs = (algo%rhs_u1(1) * u + algo%rhs_v1(1) * v) &
        + k * (algo%rhs_u1(2) * u + algo%rhs_v1(2) * v)
  sol = rhs / t
  u1 = algo%dis(1) * u + algo%dis(2) * v + algo%dis(3) * sol
  v1 = algo%vel(1) * u + algo%vel(2) * v + algo%vel(3) * sol
  u = u1
  v = v1
END SUBROUTINE OneStep

! Error of u at t = 1 with nstep steps, exact u = EXP(-k t)
FUNCTION ErrorAtOne(algo, nstep) RESULT(ans)
  TYPE(SDAlgorithm1_), INTENT(INOUT) :: algo
  INTEGER(I4B), INTENT(IN) :: nstep
  REAL(DFP) :: ans

  REAL(DFP) :: u, v
  INTEGER(I4B) :: n

  CALL algo%Initiate(dt=1.0_DFP / REAL(nstep, DFP))
  u = 1.0_DFP
  v = -k * u
  DO n = 1, nstep
    CALL OneStep(algo, u, v)
  END DO
  ans = ABS(u - EXP(-k))
END FUNCTION ErrorAtOne

! True if a and b are equal within tol
FUNCTION Equal(a, b) RESULT(ans)
  REAL(DFP), INTENT(IN) :: a(:), b(:)
  LOGICAL :: ans

  ans = ALL(ABS(a - b) .LT. tol)
END FUNCTION Equal

END PROGRAM main
