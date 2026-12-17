!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: NewmarkBetaMethod of SDAlgorithm2_
!
! NewmarkBetaMethod stores beta, gamma and the form. Initiate(dt)
! computes the coefficients.
!
!- Test 1: the defaults are beta = 1/4 and gamma = 1/2 (average
!  acceleration), form U, name NEWM, not initiated.
!- Test 2: the form argument "a" selects the a-form.
!- Test 3: the average acceleration method conserves the energy of
!  u'' + w^2 u = 0: (w u)^2 + v^2 stays the same after 100 steps.
!- Test 4: it is second order. Halving dt divides the error of u at
!  t = 1 by about 4.
!- Test 5: the coefficients do not depend on an earlier method.

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE SDAlgorithm2_Class, ONLY: SDAlgorithm2_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), PARAMETER :: w2 = 4.0_DFP
!! square of the frequency of u'' + w^2 u = 0
TYPE(SDAlgorithm2_) :: obj

! Test 1: default parameters
BLOCK
  CALL obj%NewmarkBetaMethod()
  CALL OK(obj%name .EQ. "NEWM", "name = NEWM")
  CALL OK(ABS(obj%beta - 0.25_DFP) .LT. tol, "default beta = 1/4")
  CALL OK(ABS(obj%gamma - 0.5_DFP) .LT. tol, "default gamma = 1/2")
  CALL OK(obj%GetForm() .EQ. "U", "default form = U")
  CALL OK(.NOT. obj%IsInitiated(), "not initiated")
END BLOCK

! Test 2: the form argument
BLOCK
  CALL obj%NewmarkBetaMethod(beta=0.3_DFP, gamma=0.6_DFP, FORM="a")
  CALL OK(obj%GetForm() .EQ. "A", "form = A")
  CALL OK(ABS(obj%beta - 0.3_DFP) .LT. tol, "beta = 0.3")
  CALL OK(ABS(obj%gamma - 0.6_DFP) .LT. tol, "gamma = 0.6")
  CALL obj%Initiate(dt=0.1_DFP)
  CALL OK(ABS(obj%tanmat(3) - 0.003_DFP) .LT. tol, &
          "a-form tanmat(3) = beta dt^2")
END BLOCK

! Test 3: average acceleration conserves the energy. Test 2 selected the
! a-form, and the method keeps it, so select the u-form.
BLOCK
  REAL(DFP) :: x(3), e0, e1
  INTEGER(I4B) :: n

  CALL obj%NewmarkBetaMethod(FORM="U")
  CALL obj%Initiate(dt=0.1_DFP)
  x = [1.0_DFP, 0.5_DFP, -w2]
  e0 = w2 * x(1)**2 + x(2)**2
  DO n = 1, 100
    x = OneStep(obj, x)
  END DO
  e1 = w2 * x(1)**2 + x(2)**2
  CALL OK(ABS(e1 - e0) .LT. 1.0E-8_DFP, "energy is conserved")
END BLOCK

! Test 4: second order accuracy
BLOCK
  REAL(DFP) :: err1, err2, ratio

  err1 = ErrorAtOne(obj, 20)
  err2 = ErrorAtOne(obj, 40)
  ratio = err1 / err2
  CALL OK(ratio .GT. 3.8_DFP .AND. ratio .LT. 4.2_DFP, &
          "error ratio about 4")
END BLOCK

! Test 5: an earlier method does not change the coefficients
BLOCK
  TYPE(SDAlgorithm2_) :: obj2

  CALL obj%CollocationMethod()
  CALL obj%NewmarkBetaMethod()
  CALL obj%Initiate(dt=0.1_DFP)
  CALL obj2%NewmarkBetaMethod()
  CALL obj2%Initiate(dt=0.1_DFP)
  CALL OK(ALL(ABS(obj%tanmat - obj2%tanmat) .LT. tol) .AND. &
          ALL(ABS(obj%dis - obj2%dis) .LT. tol) .AND. &
          ABS(obj%forceTime - 1.0_DFP) .LT. tol, &
          "same coefficients after CollocationMethod")
END BLOCK

CONTAINS

! One step of u'' + w2 u = 0; x = (u, v, a) at tn and at t(n+1)
FUNCTION OneStep(algo, x) RESULT(ans)
  TYPE(SDAlgorithm2_), INTENT(IN) :: algo
  REAL(DFP), INTENT(IN) :: x(3)
  REAL(DFP) :: ans(3)

  REAL(DFP) :: mck(3), tt, rhs, sol, y(4)

  mck = [1.0_DFP, 0.0_DFP, w2]
  tt = DOT_PRODUCT(algo%tanmat, mck)
  rhs = DOT_PRODUCT(mck, algo%rhs_u1) * x(1) &
        + DOT_PRODUCT(mck, algo%rhs_v1) * x(2) &
        + DOT_PRODUCT(mck, algo%rhs_a1) * x(3)
  sol = rhs / tt
  y = [x, sol]
  ans(1) = DOT_PRODUCT(algo%dis, y)
  ans(2) = DOT_PRODUCT(algo%vel, y)
  ans(3) = DOT_PRODUCT(algo%acc, y)
END FUNCTION OneStep

! Error of u at t = 1 with nstep steps, exact u = COS(w t)
FUNCTION ErrorAtOne(algo, nstep) RESULT(ans)
  TYPE(SDAlgorithm2_), INTENT(INOUT) :: algo
  INTEGER(I4B), INTENT(IN) :: nstep
  REAL(DFP) :: ans

  REAL(DFP) :: x(3)
  INTEGER(I4B) :: n

  CALL algo%NewmarkBetaMethod()
  CALL algo%Initiate(dt=1.0_DFP / REAL(nstep, DFP))
  x = [1.0_DFP, 0.0_DFP, -w2]
  DO n = 1, nstep
    x = OneStep(algo, x)
  END DO
  ans = ABS(x(1) - COS(SQRT(w2)))
END FUNCTION ErrorAtOne

END PROGRAM main
