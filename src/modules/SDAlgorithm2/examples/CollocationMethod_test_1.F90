!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: CollocationMethod of SDAlgorithm2_
!
! CollocationMethod stores beta, gamma, theta and the form.
!
!- Test 1: the defaults are beta = 1/6, gamma = 1/2 and theta = 1.4
!  (Wilson theta), form U, name COLL.
!- Test 2: with dt = 0.1 the force time is tn + theta dt, and the
!  interpolated force weights are rhs_f1 = 1 - theta = -0.4 and
!  rhs_f2 = theta = 1.4.
!- Test 3: theta = 1 gives the Newmark coefficients with the same beta
!  and gamma, in the u-form and in the a-form.
!- Test 4: in the a-form, acc = [0, 0, 1 - 1/theta, 1/theta].

PROGRAM main
USE GlobalData, ONLY: DFP
USE SDAlgorithm2_Class, ONLY: SDAlgorithm2_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
TYPE(SDAlgorithm2_) :: obj

! Test 1: default parameters
BLOCK
  CALL obj%CollocationMethod()
  CALL OK(obj%name .EQ. "COLL", "name = COLL")
  CALL OK(ABS(obj%beta - 1.0_DFP / 6.0_DFP) .LT. tol, "beta = 1/6")
  CALL OK(ABS(obj%gamma - 0.5_DFP) .LT. tol, "gamma = 1/2")
  CALL OK(ABS(obj%theta - 1.4_DFP) .LT. tol, "theta = 1.4")
  CALL OK(obj%GetForm() .EQ. "U", "form = U")
END BLOCK

! Test 2: force time and force weights
BLOCK
  CALL obj%Initiate(dt=0.1_DFP)
  CALL OK(ABS(obj%forceTime - 1.4_DFP) .LT. tol, "forceTime = 1.4")
  CALL OK(ABS(obj%GetForceTime(0.0_DFP) - 0.14_DFP) .LT. tol, &
          "GetForceTime(0) = 0.14")
  CALL OK(ABS(obj%rhs_f1 + 0.4_DFP) .LT. tol .AND. &
          ABS(obj%rhs_f2 - 1.4_DFP) .LT. tol, "rhs_f = [-0.4, 1.4]")
END BLOCK

! Test 3: theta = 1 is Newmark, in both forms
BLOCK
  CALL OK(SameAsNewmark("U"), "theta = 1, u-form: Newmark")
  CALL OK(SameAsNewmark("A"), "theta = 1, a-form: Newmark")
END BLOCK

! Test 4: a-form acceleration update
BLOCK
  CALL obj%CollocationMethod(theta=2.0_DFP, FORM="A")
  CALL obj%Initiate(dt=0.1_DFP)
  CALL OK(ALL(ABS(obj%acc - [0.0_DFP, 0.0_DFP, 0.5_DFP, 0.5_DFP]) &
              .LT. tol), "theta = 2, a-form: acc")
END BLOCK

CONTAINS

! True if collocation with theta = 1 has the Newmark coefficients
FUNCTION SameAsNewmark(form) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: form
  LOGICAL :: ans

  REAL(DFP), PARAMETER :: b = 0.3_DFP, g = 0.6_DFP, h = 0.1_DFP
  TYPE(SDAlgorithm2_) :: coll, newm

  CALL coll%CollocationMethod(beta=b, gamma=g, theta=1.0_DFP, FORM=form)
  CALL coll%Initiate(dt=h)
  CALL newm%NewmarkBetaMethod(beta=b, gamma=g, FORM=form)
  CALL newm%Initiate(dt=h)
  ans = Same(coll%tanmat, newm%tanmat) .AND. &
        Same(coll%rhs_u1, newm%rhs_u1) .AND. &
        Same(coll%rhs_v1, newm%rhs_v1) .AND. &
        Same(coll%rhs_a1, newm%rhs_a1) .AND. &
        Same(coll%dis, newm%dis) .AND. Same(coll%vel, newm%vel) .AND. &
        Same(coll%acc, newm%acc) .AND. &
        ABS(coll%forceTime - newm%forceTime) .LT. tol
END FUNCTION SameAsNewmark

! True if a and b are equal within a relative tolerance
FUNCTION Same(a, b) RESULT(ans)
  REAL(DFP), INTENT(IN) :: a(:), b(:)
  LOGICAL :: ans

  ans = ALL(ABS(a - b) .LE. tol * MAX(1.0_DFP, ABS(b)))
END FUNCTION Same

END PROGRAM main
