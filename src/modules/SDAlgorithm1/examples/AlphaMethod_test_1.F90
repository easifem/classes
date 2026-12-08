!> author: Vikas Sharma, Ph. D.
! date: 2026-12-05
! summary: AlphaMethod and Initiate of SDAlgorithm1_
!
! AlphaMethod stores alpha, and Initiate(dt) computes the coefficients,
! which contain dt. With h = dt = 0.1:
!
!- alpha = 0.5 (Crank-Nicolson): tanmat = [10, 0.5],
!  rhs_u1 = [10, -0.5], rhs_f = [0.5, 0.5], vel = [-20, -1, 20],
!  initialGuess = [1, 0.05].
!- alpha = 1 (backward Euler): tanmat = [10, 1], rhs_u1 = [10, 0],
!  rhs_f = [0, 1], vel = [-10, 0, 10], initialGuess = [1, 0].
!
! One step of m u' + k u = 0 with m = 1, k = 2, u(0) = 1 and v(0) = -2
! uses the coefficients as a kernel does. Crank-Nicolson gives
! u = (1 - k h/2) / (1 + k h/2) and v = -k u.

PROGRAM main
USE GlobalData, ONLY: DFP
USE SDAlgorithm1_Class, ONLY: SDAlgorithm1_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP, h = 0.1_DFP
TYPE(SDAlgorithm1_) :: obj

! Test 1: AlphaMethod only stores alpha
BLOCK
  CALL obj%AlphaMethod()
  CALL OK(ABS(obj%alpha - 0.5_DFP) .LT. tol, "default alpha = 0.5")
  CALL OK(obj%name .EQ. "ALPH", "name = ALPH")
  CALL OK(.NOT. obj%IsInitiated(), "not initiated after AlphaMethod")
END BLOCK

! Test 2: coefficients of Crank-Nicolson
BLOCK
  CALL obj%Initiate(dt=h)
  CALL OK(obj%IsInitiated(), "CN: IsInitiated")
  CALL OK(Equal(obj%tanmat, [10.0_DFP, 0.5_DFP]), "CN: tanmat")
  CALL OK(Equal(obj%rhs_u1, [10.0_DFP, -0.5_DFP]), "CN: rhs_u1")
  CALL OK(Equal(obj%rhs_v1, [0.0_DFP, 0.0_DFP]), "CN: rhs_v1")
  CALL OK(ABS(obj%rhs_f1 - 0.5_DFP) .LT. tol .AND. &
          ABS(obj%rhs_f2 - 0.5_DFP) .LT. tol, "CN: rhs_f1, rhs_f2")
  CALL OK(Equal(obj%dis, [0.0_DFP, 0.0_DFP, 1.0_DFP]), "CN: dis")
  CALL OK(Equal(obj%vel, [-20.0_DFP, -1.0_DFP, 20.0_DFP]), "CN: vel")
  CALL OK(Equal(obj%initialGuess, [1.0_DFP, 0.05_DFP]), &
          "CN: initialGuess")
  CALL OK(ABS(obj%forceTime - 0.5_DFP) .LT. tol, "CN: forceTime")
  CALL OK(ALL(obj%rhs_v1_zero) .AND. ALL(obj%dis_zero(1:2)) .AND. &
          .NOT. obj%dis_zero(3), "CN: zero flags")
END BLOCK

! Test 3: one step of m u' + k u = 0 with Crank-Nicolson
BLOCK
  REAL(DFP), PARAMETER :: m = 1.0_DFP, k = 2.0_DFP
  REAL(DFP) :: u0, v0, t, rhs, sol, u1, v1

  u0 = 1.0_DFP
  v0 = -k * u0 / m
  t = obj%tanmat(1) * m + obj%tanmat(2) * k
  rhs = m * (obj%rhs_u1(1) * u0 + obj%rhs_v1(1) * v0) &
        + k * (obj%rhs_u1(2) * u0 + obj%rhs_v1(2) * v0)
  sol = rhs / t
  u1 = obj%dis(1) * u0 + obj%dis(2) * v0 + obj%dis(3) * sol
  v1 = obj%vel(1) * u0 + obj%vel(2) * v0 + obj%vel(3) * sol
  CALL OK(ABS(u1 - (1.0_DFP - k * h / 2) / (1.0_DFP + k * h / 2)) &
          .LT. tol, "CN step: u")
  CALL OK(ABS(v1 + k * u1 / m) .LT. tol, "CN step: v = -k u / m")
END BLOCK

! Test 4: coefficients of backward Euler
BLOCK
  CALL obj%AlphaMethod(alpha=1.0_DFP)
  CALL obj%Initiate(dt=h)
  CALL OK(Equal(obj%tanmat, [10.0_DFP, 1.0_DFP]), "BE: tanmat")
  CALL OK(Equal(obj%rhs_u1, [10.0_DFP, 0.0_DFP]), "BE: rhs_u1")
  CALL OK(ABS(obj%rhs_f1) .LT. tol .AND. &
          ABS(obj%rhs_f2 - 1.0_DFP) .LT. tol, "BE: rhs_f1, rhs_f2")
  CALL OK(Equal(obj%vel, [-10.0_DFP, 0.0_DFP, 10.0_DFP]), "BE: vel")
  CALL OK(Equal(obj%initialGuess, [1.0_DFP, 0.0_DFP]), &
          "BE: initialGuess")
  CALL OK(obj%rhs_u1_zero(2) .AND. obj%rhs_f1_zero, "BE: zero flags")
END BLOCK

! Test 5: Initiate again with another dt
BLOCK
  CALL obj%Initiate(dt=0.5_DFP)
  CALL OK(Equal(obj%tanmat, [2.0_DFP, 1.0_DFP]), "dt = 0.5: tanmat")
  CALL OK(ABS(obj%dt - 0.5_DFP) .LT. tol, "dt = 0.5: dt")
END BLOCK

! Test 6: DEALLOCATE resets the object
BLOCK
  CALL obj%DEALLOCATE()
  CALL OK(.NOT. obj%IsInitiated(), "DEALLOCATE: not initiated")
  CALL OK(ABS(obj%alpha - 0.5_DFP) .LT. tol, "DEALLOCATE: alpha")
  CALL OK(ALL(obj%tanmat_zero), "DEALLOCATE: tanmat_zero")
END BLOCK

CONTAINS

! True if a and b are equal within tol
FUNCTION Equal(a, b) RESULT(ans)
  REAL(DFP), INTENT(IN) :: a(:), b(:)
  LOGICAL :: ans

  ans = ALL(ABS(a - b) .LT. tol)
END FUNCTION Equal

END PROGRAM main
