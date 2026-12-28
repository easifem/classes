!> author: Shion Shimizu
! date: 2026-12-26
! summary: Initiate of AbstractSingleStepSDAlgorithm2_, through
!   SingleSolveSDAlgorithm2_
!
!- Test 1: Initiate allocates the coefficients for the substeps of the
!  method, stores dt and marks the object as initiated.
!- Test 2: the u-form and the a-form give the same steps. A kernel
!  solves each substep of u'' + c u' + k u = 0 with the coefficients;
!  after 50 steps both forms give the same state, for every method.
!- Test 3: in a debug build, Initiate raises an error without a method,
!  for dt <= 0 and for beta = 0 in the u-form; the object is then not
!  initiated. The a-form allows beta = 0 in every build.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_ERROR
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE SingleSolveSDAlgorithm2_Class, ONLY: SingleSolveSDAlgorithm2_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), PARAMETER :: dt = 0.1_DFP
REAL(DFP), PARAMETER :: mck(3) = [1.0_DFP, 0.4_DFP, 4.0_DFP]
!! mass, damping and stiffness of u'' + c u' + k u = 0
TYPE(SingleSolveSDAlgorithm2_) :: obj
INTEGER(I4B) :: nerr

! Test 1: coefficients of one substep
CALL obj%NewmarkBetaMethod()
CALL obj%Initiate(dt)

CALL OK(obj%IsInitiated(), "initiated")
CALL OK(obj%GetTotalSubstep() .EQ. 1, "one substep")
CALL OK(obj%nhist .EQ. 3, "nhist = 3")
CALL OK(ABS(obj%dt - dt) .LT. tol, "dt is stored")
CALL OK(obj%GetCurrentSubstep() .EQ. 1, "current substep = 1")
CALL OK(ALL(SHAPE(obj%tanmat) .EQ. [3, 1]), "tanmat(3, 1)")
CALL OK(ALL(SHAPE(obj%rhs) .EQ. [3, 4, 1]), "rhs(3, nhist+1, 1)")
CALL OK(SIZE(obj%dis) .EQ. 4, "dis(nhist+1)")
CALL OK(ALL(SHAPE(obj%initialGuess) .EQ. [4, 1]), "initialGuess(4, 1)")
CALL OK(LBOUND(obj%massWeight, 1) .EQ. 0 .AND. &
        UBOUND(obj%massWeight, 1) .EQ. 1, "massWeight(0:1, 1)")

! Test 2: the two forms give the same steps
CALL OK(SameSteps("NEWM"), "Newmark-beta: same steps in both forms")
CALL OK(SameSteps("HHTA"), "HHT-alpha: same steps in both forms")
CALL OK(SameSteps("GENA"), "generalized-alpha: same steps in both forms")
CALL OK(SameSteps("COLL"), "collocation: same steps in both forms")
CALL OK(SameSteps("HOUB"), "Houbolt: same steps in both forms")

! Test 3: errors in a debug build
CALL e%SetQuietMode(math%yes)
CALL e%SetStopOnError(math%no)

! A release build does not check the input, and these calls would use
! coefficients that are not allocated or divide by zero
#ifdef DEBUG_VER
CALL obj%DEALLOCATE()
CALL CountInitiate(dt)
CALL OK(nerr .EQ. 1, "no method: one error")
CALL OK(.NOT. obj%IsInitiated(), "no method: not initiated")

CALL obj%NewmarkBetaMethod()
CALL CountInitiate(0.0_DFP)
CALL OK(nerr .EQ. 1, "dt = 0: one error")

CALL obj%NewmarkBetaMethod(beta=0.0_DFP, FORM="U")
CALL CountInitiate(dt)
CALL OK(nerr .EQ. 1, "beta = 0 in the u-form: one error")
CALL OK(.NOT. obj%IsInitiated(), "beta = 0 in the u-form: not initiated")
#endif

CALL obj%NewmarkBetaMethod(beta=0.0_DFP, FORM="A")
CALL CountInitiate(dt)
CALL OK(nerr .EQ. 0 .AND. obj%IsInitiated(), &
        "beta = 0 in the a-form: no error")

CALL e%SetStopOnError(math%yes)

CONTAINS

! Calls Initiate and counts the new errors
SUBROUTINE CountInitiate(dt0)
  REAL(DFP), INTENT(IN) :: dt0

  nerr = e%GetCounter(EXCEPTION_ERROR)
  CALL obj%Initiate(dt0)
  nerr = e%GetCounter(EXCEPTION_ERROR) - nerr
END SUBROUTINE CountInitiate

! Chooses the method name with its default parameters
SUBROUTINE ChooseMethod(algo, name, aform)
  TYPE(SingleSolveSDAlgorithm2_), INTENT(INOUT) :: algo
  CHARACTER(*), INTENT(IN) :: name
  CHARACTER(*), INTENT(IN) :: aform

  SELECT CASE (name)
  CASE ("NEWM")
    CALL algo%NewmarkBetaMethod(FORM=aform)
  CASE ("HHTA")
    CALL algo%HHTAlphaMethod(FORM=aform)
  CASE ("GENA")
    CALL algo%GeneralizedAlphaMethod(FORM=aform)
  CASE ("COLL")
    CALL algo%CollocationMethod(FORM=aform)
  CASE ("HOUB")
    CALL algo%HouboltMethod(FORM=aform)
  CASE DEFAULT
    CALL algo%DEALLOCATE()
  END SELECT
END SUBROUTINE ChooseMethod

! True if 50 steps in the u-form and in the a-form give the same state
FUNCTION SameSteps(name) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: name
  LOGICAL :: ans

  TYPE(SingleSolveSDAlgorithm2_) :: ualgo, aalgo
  REAL(DFP) :: xu(3), xa(3)
  INTEGER(I4B) :: n

  CALL ChooseMethod(ualgo, name, "U")
  CALL ChooseMethod(aalgo, name, "A")
  CALL ualgo%Initiate(dt)
  CALL aalgo%Initiate(dt)

  xu = [1.0_DFP, 0.5_DFP, -(mck(2) * 0.5_DFP + mck(3)) / mck(1)]
  xa = xu
  DO n = 1, 50
    xu = OneStep(ualgo, xu)
    xa = OneStep(aalgo, xa)
  END DO
  ans = ALL(ABS(xu - xa) .LT. tol)
END FUNCTION SameSteps

! One step of u'' + c u' + k u = 0 as a kernel does it; x = (u, v, a)
! at tn and at t(n+1)
FUNCTION OneStep(algo, x) RESULT(ans)
  TYPE(SingleSolveSDAlgorithm2_), INTENT(IN) :: algo
  REAL(DFP), INTENT(IN) :: x(3)
  REAL(DFP) :: ans(3)

  REAL(DFP) :: y(algo%nhist + algo%totalSubstep), rhs
  INTEGER(I4B) :: ii, jj, kk

  y = 0.0_DFP
  y(1:3) = x
  DO kk = 1, algo%totalSubstep
    ii = algo%nhist + kk
    rhs = 0.0_DFP
    DO jj = 1, ii - 1
      rhs = rhs + DOT_PRODUCT(algo%rhs(:, jj, kk), mck) * y(jj)
    END DO
    y(ii) = rhs / DOT_PRODUCT(algo%tanmat(:, kk), mck)
  END DO
  ans(1) = DOT_PRODUCT(algo%dis, y)
  ans(2) = DOT_PRODUCT(algo%vel, y)
  ans(3) = DOT_PRODUCT(algo%acc, y)
END FUNCTION OneStep

END PROGRAM main
