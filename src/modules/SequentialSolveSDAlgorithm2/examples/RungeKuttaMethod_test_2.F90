!> author: Shion Shimizu
! date: 2026-12-26
! summary: Substeps, forms and names of the Runge-Kutta presets
!
!- Test 1: SDIRK2 has two substeps at g and 1, with g = 1 - 1/sqrt(2).
!  It is stiffly accurate, so A(n+1) is the unknown of the last
!  substep.
!- Test 2: SDIRK3 has three substeps; TRBDF2 has two, because its
!  first stage is An.
!- Test 3: RK4 in the a-form has four substeps at 1/2, 1/2, 1 and 1:
!  stages 2 to 4 and the substep that computes A(n+1). Each one solves
!  with M only.
!- Test 4: in a debug build, RK4 in the u-form and an unknown name
!  raise one error each.
!- Test 5: DEALLOCATE removes the tableau.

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
TYPE(SequentialSolveSDAlgorithm2_) :: obj
INTEGER(I4B) :: nerr

! Test 1: SDIRK2
BLOCK
  REAL(DFP) :: g

  g = 1.0_DFP - 1.0_DFP / SQRT(2.0_DFP)
  CALL obj%RungeKuttaMethod("sdirk2", FORM="A")
  CALL obj%Initiate(dt)
  CALL OK(TRIM(obj%name) .EQ. "SDIRK2", "SDIRK2: name")
  CALL OK(obj%GetTotalSubstep() .EQ. 2, "SDIRK2: two substeps")
  CALL OK(ALL(ABS(obj%substepTime - [g, 1.0_DFP]) .LT. tol), &
          "SDIRK2: substep times g and 1")
  CALL OK(ALL(ABS(obj%acc - [0.0_DFP, 0.0_DFP, 0.0_DFP, 0.0_DFP, &
                             1.0_DFP]) .LT. tol), &
          "SDIRK2: A(n+1) is the unknown of substep 2")
END BLOCK

! Test 2: SDIRK3 and TRBDF2
BLOCK
  REAL(DFP) :: g

  CALL obj%RungeKuttaMethod("SDIRK3")
  CALL obj%Initiate(dt)
  g = obj%butcherA(1, 1)
  CALL OK(obj%GetTotalSubstep() .EQ. 3, "SDIRK3: three substeps")
  CALL OK(ABS(g**3 - 3.0_DFP * g**2 + 1.5_DFP * g - 1.0_DFP / 6.0_DFP) &
          .LT. tol, "SDIRK3: g is the root of the polynomial")

  CALL obj%RungeKuttaMethod("TRBDF2")
  CALL obj%Initiate(dt)
  CALL OK(obj%GetTotalSubstep() .EQ. 2, "TRBDF2: two substeps")
  CALL OK(ABS(obj%substepTime(1) - (2.0_DFP - SQRT(2.0_DFP))) .LT. tol, &
          "TRBDF2: first substep at 2 - sqrt(2)")
END BLOCK

! Test 3: RK4 in the a-form
BLOCK
  INTEGER(I4B) :: kk
  LOGICAL :: isok

  CALL obj%RungeKuttaMethod("RK4", FORM="A")
  CALL obj%Initiate(dt)
  CALL OK(obj%IsInitiated(), "RK4, a-form: initiated")
  CALL OK(obj%GetTotalSubstep() .EQ. 4, "RK4: four substeps")
  CALL OK(ALL(ABS(obj%substepTime - [0.5_DFP, 0.5_DFP, 1.0_DFP, &
                                     1.0_DFP]) .LT. tol), &
          "RK4: substep times 1/2, 1/2, 1, 1")
  isok = .TRUE.
  DO kk = 1, 4
    isok = isok .AND. ALL(ABS(obj%tanmat(:, kk) - [1.0_DFP, 0.0_DFP, &
                                                   0.0_DFP]) .LT. tol)
  END DO
  CALL OK(isok, "RK4: every substep solves with M only")
END BLOCK

! Test 4: errors in a debug build. A release build does not check, and
! the u-form of RK4 would divide by zero.
CALL e%SetQuietMode(math%yes)
CALL e%SetStopOnError(math%no)

#ifdef DEBUG_VER
CALL obj%SetForm("U")
nerr = e%GetCounter(EXCEPTION_ERROR)
CALL obj%Initiate(dt)
nerr = e%GetCounter(EXCEPTION_ERROR) - nerr
CALL OK(nerr .EQ. 1 .AND. .NOT. obj%IsInitiated(), &
        "RK4, u-form: one error, not initiated")
#endif

nerr = e%GetCounter(EXCEPTION_ERROR)
CALL obj%RungeKuttaMethod("RK5")
nerr = e%GetCounter(EXCEPTION_ERROR) - nerr
CALL OK(nerr .EQ. one .AND. LEN_TRIM(obj%name) .EQ. 0, &
        "unknown name: one error in debug, no method")

CALL e%SetStopOnError(math%yes)

! Test 5: DEALLOCATE
CALL obj%RungeKuttaMethod("SDIRK2")
CALL obj%DEALLOCATE()
CALL OK(.NOT. ALLOCATED(obj%butcherA) .AND. &
        .NOT. ALLOCATED(obj%butcherB) .AND. &
        .NOT. ALLOCATED(obj%butcherC), "DEALLOCATE: no tableau")

END PROGRAM main
