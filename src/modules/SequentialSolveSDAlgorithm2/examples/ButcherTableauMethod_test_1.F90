!> author: Shion Shimizu
! date: 2026-12-26
! summary: ButcherTableauMethod of SequentialSolveSDAlgorithm2_
!
!- Test 1: backward Euler, a = (1), b = (1); c is the sum of the row.
!  It is stiffly accurate: one substep. It has order 1 in both forms.
!- Test 2: implicit midpoint, a = (1/2), b = (1), c = (1/2). It is not
!  stiffly accurate: a second substep computes A(n+1) with M. It has
!  order 2 in the a-form.
!- Test 3: the tableau of gamma-Bathe gives the coefficients of
!  BatheMethod.
!- Test 4: in a debug build, a tableau that is not lower triangular and
!  sizes that do not match raise one error each; no method is chosen.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_ERROR
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE SequentialSolveSDAlgorithm2_Class, ONLY: SequentialSolveSDAlgorithm2_
USE Test_Method, ONLY: OK
IMPLICIT NONE

#ifdef DEBUG_VER
INTEGER(I4B), PARAMETER :: one = 1
#else
INTEGER(I4B), PARAMETER :: one = 0
#endif

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP), PARAMETER :: mck(3) = [1.0_DFP, 0.4_DFP, 4.0_DFP]
!! mass, damping and stiffness of u'' + 0.4 u' + 4 u = 0
TYPE(SequentialSolveSDAlgorithm2_) :: obj
INTEGER(I4B) :: nerr

! Test 1: backward Euler
CALL obj%ButcherTableauMethod(a=RESHAPE([1.0_DFP], [1, 1]), &
                              b=[1.0_DFP])
CALL OK(TRIM(obj%name) .EQ. "BUTCHER", "name = BUTCHER")
CALL OK(ABS(obj%butcherC(1) - 1.0_DFP) .LT. tol, "c = sum of the row")
CALL obj%Initiate(0.1_DFP)
CALL OK(obj%GetTotalSubstep() .EQ. 1, "backward Euler: one substep")
CALL OK(ABS(Order(obj) - 1.0_DFP) .LT. 0.1_DFP, &
        "backward Euler, u-form: order 1")
CALL obj%SetForm("A")
CALL OK(ABS(Order(obj) - 1.0_DFP) .LT. 0.1_DFP, &
        "backward Euler, a-form: order 1")

! Test 2: implicit midpoint
CALL obj%ButcherTableauMethod(a=RESHAPE([0.5_DFP], [1, 1]), &
                              b=[1.0_DFP], c=[0.5_DFP], FORM="A")
CALL obj%Initiate(0.1_DFP)
CALL OK(obj%GetTotalSubstep() .EQ. 2, "implicit midpoint: two substeps")
CALL OK(ALL(ABS(obj%tanmat(:, 2) - [1.0_DFP, 0.0_DFP, 0.0_DFP]) &
            .LT. tol), "implicit midpoint: substep 2 solves with M")
CALL OK(ABS(Order(obj) - 2.0_DFP) .LT. 0.1_DFP, &
        "implicit midpoint, a-form: order 2")

! Test 3: tableau of gamma-Bathe
BLOCK
  TYPE(SequentialSolveSDAlgorithm2_) :: obj2
  REAL(DFP) :: a(3, 3), b0, b2, s

  s = 0.6_DFP
  b0 = 0.5_DFP / (2.0_DFP - s)
  b2 = (1.0_DFP - s) / (2.0_DFP - s)
  a = 0.0_DFP
  a(2, 1:2) = 0.5_DFP * s
  a(3, :) = [b0, b0, b2]
  CALL obj%ButcherTableauMethod(a=a, b=a(3, :), c=[0.0_DFP, s, 1.0_DFP], &
                                FORM="U")
  CALL obj2%BatheMethod(splittingRatio=s, FORM="U")
  CALL obj%Initiate(0.1_DFP)
  CALL obj2%Initiate(0.1_DFP)
  CALL OK(ALL(ABS(obj%tanmat - obj2%tanmat) .LT. tol) .AND. &
          ALL(ABS(obj%rhs - obj2%rhs) .LT. tol * MAX(1.0_DFP, &
                                                     ABS(obj2%rhs))) &
          .AND. ALL(ABS(obj%dis - obj2%dis) .LT. tol) .AND. &
          ALL(ABS(obj%vel - obj2%vel) .LT. tol * MAX(1.0_DFP, &
                                                     ABS(obj2%vel))), &
          "tableau of gamma-Bathe: coefficients of BatheMethod")
END BLOCK

! Test 4: wrong tableaus
CALL e%SetQuietMode(math%yes)
CALL e%SetStopOnError(math%no)

nerr = e%GetCounter(EXCEPTION_ERROR)
CALL obj%ButcherTableauMethod(a=RESHAPE([0.5_DFP, 0.5_DFP, 0.5_DFP, &
                                         0.5_DFP], [2, 2]), &
                              b=[0.5_DFP, 0.5_DFP])
nerr = e%GetCounter(EXCEPTION_ERROR) - nerr
CALL OK(nerr .EQ. one, "not lower triangular: one error in debug")

nerr = e%GetCounter(EXCEPTION_ERROR)
CALL obj%ButcherTableauMethod(a=RESHAPE([1.0_DFP], [1, 1]), &
                              b=[0.5_DFP, 0.5_DFP])
nerr = e%GetCounter(EXCEPTION_ERROR) - nerr
CALL OK(nerr .EQ. one, "sizes do not match: one error in debug")

CALL e%SetStopOnError(math%yes)

CONTAINS

! Observed order of the free vibration error at t = 1, 40 and 80 steps
FUNCTION Order(algo) RESULT(ans)
  TYPE(SequentialSolveSDAlgorithm2_), INTENT(INOUT) :: algo
  REAL(DFP) :: ans

  ans = LOG(ErrorAtOne(algo, 40) / ErrorAtOne(algo, 80)) / LOG(2.0_DFP)
END FUNCTION Order

! Error of u at t = 1 for u(0) = 1, v(0) = 0
FUNCTION ErrorAtOne(algo, nstep) RESULT(ans)
  TYPE(SequentialSolveSDAlgorithm2_), INTENT(INOUT) :: algo
  INTEGER(I4B), INTENT(IN) :: nstep
  REAL(DFP) :: ans

  REAL(DFP) :: x(3), wd
  INTEGER(I4B) :: n

  CALL algo%Initiate(1.0_DFP / REAL(nstep, DFP))
  x = [1.0_DFP, 0.0_DFP, -4.0_DFP]
  DO n = 1, nstep
    x = OneStep(algo, x)
  END DO
  wd = SQRT(4.0_DFP - 0.04_DFP)
  ans = ABS(x(1) - EXP(-0.2_DFP) * (COS(wd) + 0.2_DFP / wd * SIN(wd)))
END FUNCTION ErrorAtOne

! One step of u'' + 0.4 u' + 4 u = 0 as a kernel does it
FUNCTION OneStep(algo, x) RESULT(ans)
  TYPE(SequentialSolveSDAlgorithm2_), INTENT(IN) :: algo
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
