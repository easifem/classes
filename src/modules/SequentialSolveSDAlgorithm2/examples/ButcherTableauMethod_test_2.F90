!> author: Shion Shimizu
! date: 2026-12-27
! summary: Runge-Kutta-Nystrom tableaus in ButcherTableauMethod
!
! Newmark-beta is the tableau
! a = [[0, 0], [1 - gamma, gamma]], b = [1 - gamma, gamma],
! abar = [[0, 0], [1/2 - beta, beta]], bbar = [1/2 - beta, beta].
! Its first stage is An, and it is stiffly accurate: one substep.
!
!- Test 1: Newmark-beta with beta = 0.3, gamma = 0.6 gives the
!  coefficients and zero flags of NewmarkBetaMethod of
!  SingleSolveSDAlgorithm2_, in both forms and for both force
!  evaluations. In the a-form the guess is also the same.
!- Test 2: the order is 2 for gamma = 1/2 and 1 for gamma = 0.6, in
!  both forms.
!- Test 3: without abar and bbar the method is the Runge-Kutta method:
!  abar = a a and bbar = a^T b give the same coefficients.
!- Test 4: central difference (beta = 0, gamma = 1/2) has abar_22 = 0.
!  It works in the a-form. In a debug build, the u-form raises one error
!  at Initiate.
!- Test 5: in a debug build, abar without bbar, abar that is not lower
!  triangular and abar of the wrong size raise one error each.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_ERROR
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE SequentialSolveSDAlgorithm2_Class, ONLY: SequentialSolveSDAlgorithm2_
USE SingleSolveSDAlgorithm2_Class, ONLY: SingleSolveSDAlgorithm2_
USE Test_Method, ONLY: OK
IMPLICIT NONE

#ifdef DEBUG_VER
INTEGER(I4B), PARAMETER :: one = 1
#else
INTEGER(I4B), PARAMETER :: one = 0
#endif

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP), PARAMETER :: dt = 0.1_DFP
REAL(DFP), PARAMETER :: mck(3) = [1.0_DFP, 0.4_DFP, 4.0_DFP]
!! mass, damping and stiffness of u'' + 0.4 u' + 4 u = 0
CHARACTER(1), PARAMETER :: forms(2) = ["U", "A"]
CHARACTER(1), PARAMETER :: fevals(2) = ["I", "E"]
TYPE(SequentialSolveSDAlgorithm2_) :: obj
INTEGER(I4B) :: ii, jj, nerr

! Test 1: Newmark-beta as a tableau
DO ii = 1, 2
  DO jj = 1, 2
    BLOCK
      TYPE(SingleSolveSDAlgorithm2_) :: old

      CALL Newmark(obj, 0.3_DFP, 0.6_DFP, forms(ii))
      CALL old%NewmarkBetaMethod(beta=0.3_DFP, gamma=0.6_DFP, &
                                 FORM=forms(ii))
      CALL obj%SetForceEvaluation(fevals(jj))
      CALL old%SetForceEvaluation(fevals(jj))
      CALL obj%Initiate(dt)
      CALL old%Initiate(dt)
      CALL OK(SameAsOld(obj, old), "Newmark tableau, form "//forms(ii)// &
              ", force "//fevals(jj)//": same as NewmarkBetaMethod")
    END BLOCK
  END DO
END DO

! Test 2: order of Newmark-beta
DO ii = 1, 2
  CALL Newmark(obj, 0.3_DFP, 0.5_DFP, forms(ii))
  CALL OK(ABS(Order(obj) - 2.0_DFP) .LT. 0.1_DFP, &
          "Newmark tableau, gamma = 1/2, form "//forms(ii)//": order 2")
  CALL Newmark(obj, 0.3_DFP, 0.6_DFP, forms(ii))
  CALL OK(ABS(Order(obj) - 1.0_DFP) .LT. 0.1_DFP, &
          "Newmark tableau, gamma = 0.6, form "//forms(ii)//": order 1")
END DO

! Test 3: abar = a a and bbar = a^T b give the Runge-Kutta method
BLOCK
  TYPE(SequentialSolveSDAlgorithm2_) :: rk
  REAL(DFP) :: a(2, 2), b(2), g

  g = 1.0_DFP - 1.0_DFP / SQRT(2.0_DFP)
  a = RESHAPE([g, 1.0_DFP - g, 0.0_DFP, g], [2, 2])
  b = a(2, :)
  CALL rk%ButcherTableauMethod(a=a, b=b, FORM="U")
  CALL OK(.NOT. ALLOCATED(rk%butcherAbar) .AND. &
          .NOT. ALLOCATED(rk%butcherBbar), &
          "without abar and bbar: none stored")
  CALL obj%ButcherTableauMethod(a=a, b=b, abar=MATMUL(a, a), &
                                bbar=MATMUL(b, a), FORM="U")
  CALL rk%Initiate(dt)
  CALL obj%Initiate(dt)
  CALL OK(rk%GetTotalSubstep() .EQ. obj%GetTotalSubstep() .AND. &
          Near(PACK(obj%tanmat, .TRUE.), PACK(rk%tanmat, .TRUE.)) .AND. &
          Near(PACK(obj%rhs, .TRUE.), PACK(rk%rhs, .TRUE.)) .AND. &
          Near(obj%dis, rk%dis) .AND. Near(obj%vel, rk%vel) .AND. &
          Near(obj%acc, rk%acc), &
          "abar = a a, bbar = a^T b: the Runge-Kutta coefficients")
END BLOCK

! Test 4: central difference
CALL Newmark(obj, 0.0_DFP, 0.5_DFP, "A")
CALL obj%Initiate(dt)
CALL OK(obj%IsInitiated() .AND. obj%GetTotalSubstep() .EQ. 1, &
        "central difference, a-form: initiated, one substep")
CALL OK(Near(obj%tanmat(:, 1), [1.0_DFP, 0.5_DFP * dt, 0.0_DFP]), &
        "central difference, a-form: tanmat = (1, dt/2, 0)")

CALL e%SetQuietMode(math%yes)
CALL e%SetStopOnError(math%no)

#ifdef DEBUG_VER
CALL obj%SetForm("U")
nerr = e%GetCounter(EXCEPTION_ERROR)
CALL obj%Initiate(dt)
nerr = e%GetCounter(EXCEPTION_ERROR) - nerr
CALL OK(nerr .EQ. 1 .AND. .NOT. obj%IsInitiated(), &
        "central difference, u-form: one error, not initiated")
#endif

! Test 5: wrong abar and bbar
nerr = e%GetCounter(EXCEPTION_ERROR)
CALL obj%ButcherTableauMethod(a=RESHAPE([1.0_DFP], [1, 1]), &
                              b=[1.0_DFP], &
                              abar=RESHAPE([0.5_DFP], [1, 1]))
nerr = e%GetCounter(EXCEPTION_ERROR) - nerr
CALL OK(nerr .EQ. one, "abar without bbar: one error in debug")

nerr = e%GetCounter(EXCEPTION_ERROR)
CALL obj%ButcherTableauMethod(a=RESHAPE([0.5_DFP, 0.5_DFP, 0.0_DFP, &
                                         0.5_DFP], [2, 2]), &
                              b=[0.5_DFP, 0.5_DFP], &
                              abar=RESHAPE([0.25_DFP, 0.25_DFP, &
                                            0.25_DFP, 0.25_DFP], [2, 2]), &
                              bbar=[0.25_DFP, 0.25_DFP])
nerr = e%GetCounter(EXCEPTION_ERROR) - nerr
CALL OK(nerr .EQ. one, "abar not lower triangular: one error in debug")

nerr = e%GetCounter(EXCEPTION_ERROR)
CALL obj%ButcherTableauMethod(a=RESHAPE([1.0_DFP], [1, 1]), &
                              b=[1.0_DFP], &
                              abar=RESHAPE([0.5_DFP, 0.0_DFP, 0.0_DFP, &
                                            0.5_DFP], [2, 2]), &
                              bbar=[0.5_DFP])
nerr = e%GetCounter(EXCEPTION_ERROR) - nerr
CALL OK(nerr .EQ. one, "abar of the wrong size: one error in debug")

CALL e%SetStopOnError(math%yes)

CONTAINS

! Chooses Newmark-beta as a Runge-Kutta-Nystrom tableau
SUBROUTINE Newmark(algo, beta, gamma, aform)
  TYPE(SequentialSolveSDAlgorithm2_), INTENT(INOUT) :: algo
  REAL(DFP), INTENT(IN) :: beta
  REAL(DFP), INTENT(IN) :: gamma
  CHARACTER(*), INTENT(IN) :: aform

  REAL(DFP) :: a(2, 2), abar(2, 2)

  a = 0.0_DFP
  a(2, :) = [1.0_DFP - gamma, gamma]
  abar = 0.0_DFP
  abar(2, :) = [0.5_DFP - beta, beta]
  CALL algo%ButcherTableauMethod(a=a, b=a(2, :), abar=abar, &
                                 bbar=abar(2, :), FORM=aform)
END SUBROUTINE Newmark

! True if a and b agree within the relative tolerance tol
FUNCTION Near(a, b) RESULT(ans)
  REAL(DFP), INTENT(IN) :: a(:)
  REAL(DFP), INTENT(IN) :: b(:)
  LOGICAL(LGT) :: ans

  ans = ALL(ABS(a - b) .LE. tol * MAX(1.0_DFP, ABS(b)))
END FUNCTION Near

! True if algo has the coefficients and the zero flags of old
FUNCTION SameAsOld(algo, old) RESULT(ans)
  TYPE(SequentialSolveSDAlgorithm2_), INTENT(IN) :: algo
  TYPE(SingleSolveSDAlgorithm2_), INTENT(IN) :: old
  LOGICAL(LGT) :: ans

  ans = algo%GetTotalSubstep() .EQ. old%GetTotalSubstep()
  IF (.NOT. ans) RETURN

  ans = Near(PACK(algo%tanmat, .TRUE.), PACK(old%tanmat, .TRUE.)) &
        .AND. Near(PACK(algo%rhs, .TRUE.), PACK(old%rhs, .TRUE.)) &
        .AND. Near(algo%rhs_f1, old%rhs_f1) &
        .AND. Near(algo%rhs_f2, old%rhs_f2) &
        .AND. Near(algo%dis, old%dis) &
        .AND. Near(algo%vel, old%vel) &
        .AND. Near(algo%acc, old%acc) &
        .AND. Near(algo%forceTime, old%forceTime) &
        .AND. Near(algo%substepTime, old%substepTime)

  ans = ans .AND. ALL(algo%tanmat_zero .EQV. old%tanmat_zero) &
        .AND. ALL(algo%rhs_zero .EQV. old%rhs_zero) &
        .AND. ALL(algo%dis_zero .EQV. old%dis_zero) &
        .AND. ALL(algo%vel_zero .EQV. old%vel_zero) &
        .AND. ALL(algo%acc_zero .EQV. old%acc_zero)

  IF (algo%GetForm() .EQ. "A") THEN
    ans = ans .AND. Near(PACK(algo%initialGuess, .TRUE.), &
                         PACK(old%initialGuess, .TRUE.)) &
          .AND. ALL(algo%initialGuess_zero .EQV. old%initialGuess_zero)
  END IF
END FUNCTION SameAsOld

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
