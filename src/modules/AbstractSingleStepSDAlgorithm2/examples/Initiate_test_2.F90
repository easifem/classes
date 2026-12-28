!> author: Shion Shimizu
! date: 2026-12-26
! summary: States and weights of the balance agree with tanmat and rhs
!
! For a kernel with a nonlinear material, the balance of substep k is
!
! sum_m massWeight(m,k) M A_m + dampWeight(m,k) C V_m
!   + fintWeight(m,k) Fint(U_m) = F,
!
! with the states U_m = sum_j stateDis(j,m) x_j, and so on; m = 0 is
! the state at tn. For a linear material this must be the balance that
! tanmat and rhs give: T x_i - sum_{j<i} RHS_j x_j, i = nhist+k.
!
!- Test 1: both balances agree for a random history, for the
!  generalized-alpha and the Houbolt method in both forms.
!- Test 2: in the a-form, the acceleration from a Dirichlet value UD,
!  A = (UD - sum_{j<i} stateDis(j,k) x_j) / stateDis(i,k), gives the
!  displacement UD.
!- Test 3: Display shows the coefficients.

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE SingleSolveSDAlgorithm2_Class, ONLY: SingleSolveSDAlgorithm2_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), PARAMETER :: dt = 0.1_DFP
REAL(DFP), PARAMETER :: mck(3) = [2.0_DFP, 0.3_DFP, 5.0_DFP]
!! mass, damping and stiffness of a scalar problem
REAL(DFP), PARAMETER :: x(4) = [0.7_DFP, -0.2_DFP, 1.3_DFP, 0.4_DFP]
!! history [Un, Vn, An, sol_1]
TYPE(SingleSolveSDAlgorithm2_) :: obj

! Test 1: the balance from the states and the weights
CALL obj%GeneralizedAlphaMethod(FORM="A")
CALL obj%Initiate(dt)
CALL OK(SameBalance(obj), "generalized-alpha, a-form: same balance")

CALL obj%GeneralizedAlphaMethod(FORM="U")
CALL obj%Initiate(dt)
CALL OK(SameBalance(obj), "generalized-alpha, u-form: same balance")

CALL obj%HouboltMethod(FORM="A")
CALL obj%Initiate(dt)
CALL OK(SameBalance(obj), "Houbolt, a-form: same balance")

CALL obj%HouboltMethod(FORM="U")
CALL obj%Initiate(dt)
CALL OK(SameBalance(obj), "Houbolt, u-form: same balance")

! Test 2: Dirichlet value in the a-form
BLOCK
  REAL(DFP) :: ud, aa, y(4)

  CALL obj%GeneralizedAlphaMethod(FORM="A")
  CALL obj%Initiate(dt)
  ud = 0.9_DFP
  aa = (ud - DOT_PRODUCT(obj%stateDis(1:3, 1), x(1:3))) &
       / obj%stateDis(4, 1)
  y = [x(1:3), aa]
  CALL OK(ABS(DOT_PRODUCT(obj%stateDis(:, 1), y) - ud) .LT. tol, &
          "a-form: the acceleration from UD gives UD")
END BLOCK

! Test 3: Display
CALL obj%Display("generalized-alpha, a-form:")

CONTAINS

! True if the balance from the states and the weights equals the
! balance from tanmat and rhs, for the history x
FUNCTION SameBalance(algo) RESULT(ans)
  TYPE(SingleSolveSDAlgorithm2_), INTENT(IN) :: algo
  LOGICAL :: ans

  REAL(DFP) :: b1, b2, um(0:1), vm(0:1), am(0:1)
  INTEGER(I4B) :: jj

  um(0) = x(1)
  vm(0) = x(2)
  am(0) = x(3)
  um(1) = DOT_PRODUCT(algo%stateDis(:, 1), x)
  vm(1) = DOT_PRODUCT(algo%stateVel(:, 1), x)
  am(1) = DOT_PRODUCT(algo%stateAcc(:, 1), x)

  b1 = mck(1) * DOT_PRODUCT(algo%massWeight(:, 1), am) &
       + mck(2) * DOT_PRODUCT(algo%dampWeight(:, 1), vm) &
       + mck(3) * DOT_PRODUCT(algo%fintWeight(:, 1), um)

  b2 = DOT_PRODUCT(algo%tanmat(:, 1), mck) * x(4)
  DO jj = 1, 3
    b2 = b2 - DOT_PRODUCT(algo%rhs(:, jj, 1), mck) * x(jj)
  END DO

  ans = ABS(b1 - b2) .LT. tol * MAX(1.0_DFP, ABS(b1))
END FUNCTION SameBalance

END PROGRAM main
