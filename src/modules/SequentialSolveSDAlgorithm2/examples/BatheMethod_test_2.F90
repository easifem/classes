!> author: Shion Shimizu
! date: 2026-12-26
! summary: Guess, tableau and checks of BatheMethod
!
!- Test 1: the Butcher tableau of gamma-Bathe with s = 0.6:
!  c = (0, s, 1), the rows (0, 0, 0), (s/2, s/2, 0), (b0, b1, b2) of A,
!  and b = (b0, b1, b2). The first stage is An, so there are two
!  substeps.
!- Test 2: the guess of the u-form is the displacement of each substep
!  for A = An. For the first substep, the trapezoidal rule over s dt,
!  it is Un + s dt Vn + (s dt)^2/2 An.
!- Test 3: TRBDF2 is gamma-Bathe with s = 2 - sqrt(2).
!- Test 4: in a debug build, a splitting ratio outside (0, 2) and
!  rhoInf outside [0, 1] raise one error each.
!- Test 5: Display.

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
REAL(DFP), PARAMETER :: dt = 0.1_DFP
REAL(DFP), PARAMETER :: s = 0.6_DFP
TYPE(SequentialSolveSDAlgorithm2_) :: obj
INTEGER(I4B) :: nerr

! Test 1: tableau
BLOCK
  REAL(DFP) :: b0, b2

  CALL obj%BatheMethod(splittingRatio=s)
  b0 = 0.5_DFP / (2.0_DFP - s)
  b2 = (1.0_DFP - s) / (2.0_DFP - s)
  CALL OK(TRIM(obj%name) .EQ. "BATH", "name = BATH")
  CALL OK(ALL(ABS(obj%butcherC - [0.0_DFP, s, 1.0_DFP]) .LT. tol), &
          "c = (0, s, 1)")
  CALL OK(ALL(ABS(obj%butcherA(1, :)) .LT. tol), "row 1 of A is zero")
  CALL OK(ALL(ABS(obj%butcherA(2, :) - [0.5_DFP * s, 0.5_DFP * s, &
                                        0.0_DFP]) .LT. tol), &
          "row 2 of A = (s/2, s/2, 0)")
  CALL OK(ALL(ABS(obj%butcherA(3, :) - [b0, b0, b2]) .LT. tol), &
          "row 3 of A = (b0, b1, b2)")
  CALL OK(ALL(ABS(obj%butcherB - [b0, b0, b2]) .LT. tol), &
          "b = (b0, b1, b2)")
  CALL obj%Initiate(dt)
  CALL OK(obj%GetTotalSubstep() .EQ. 2, "two substeps")
END BLOCK

! Test 2: guess of the u-form for substep 1
BLOCK
  REAL(DFP) :: h, guess(5)

  CALL obj%BatheMethod(splittingRatio=s, FORM="U")
  CALL obj%Initiate(dt)
  h = s * dt
  guess = [1.0_DFP, h, 0.5_DFP * h**2, 0.0_DFP, 0.0_DFP]
  CALL OK(ALL(ABS(obj%initialGuess(:, 1) - guess) .LT. tol), &
          "u-form guess of substep 1: displacement for A = An")
  CALL OK(ABS(obj%initialGuess(5, 2)) .LT. tol, &
          "u-form guess of substep 2 does not use its own unknown")
END BLOCK

! Test 3: TRBDF2 is gamma-Bathe with s = 2 - sqrt(2)
BLOCK
  TYPE(SequentialSolveSDAlgorithm2_) :: obj2

  CALL obj%BatheMethod(splittingRatio=2.0_DFP - SQRT(2.0_DFP))
  CALL obj2%RungeKuttaMethod("TRBDF2")
  CALL OK(ALL(ABS(obj%butcherA - obj2%butcherA) .LT. tol) .AND. &
          ALL(ABS(obj%butcherB - obj2%butcherB) .LT. tol) .AND. &
          ALL(ABS(obj%butcherC - obj2%butcherC) .LT. tol), &
          "TRBDF2 = gamma-Bathe with s = 2 - sqrt(2)")
END BLOCK

! Test 4: checks of the parameters
CALL e%SetQuietMode(math%yes)
CALL e%SetStopOnError(math%no)

nerr = e%GetCounter(EXCEPTION_ERROR)
CALL obj%BatheMethod(splittingRatio=2.5_DFP)
nerr = e%GetCounter(EXCEPTION_ERROR) - nerr
CALL OK(nerr .EQ. one, "splittingRatio = 2.5: one error in debug")

nerr = e%GetCounter(EXCEPTION_ERROR)
CALL obj%BatheMethod(rhoInf=1.5_DFP)
nerr = e%GetCounter(EXCEPTION_ERROR) - nerr
CALL OK(nerr .EQ. one, "rhoInf = 1.5: one error in debug")

CALL e%SetStopOnError(math%yes)
CALL e%SetQuietMode(math%no)

! Test 5: Display
CALL obj%BatheMethod(splittingRatio=s, rhoInf=0.5_DFP, FORM="A")
CALL obj%Initiate(dt)
CALL obj%Display("rho-infinity-Bathe, a-form:")

END PROGRAM main
