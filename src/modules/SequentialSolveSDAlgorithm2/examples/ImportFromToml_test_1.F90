!> author: Shion Shimizu
! date: 2026-12-26
! summary: ImportFromToml of SequentialSolveSDAlgorithm2_
!
! The file ImportFromToml_test_1.toml has six tables.
!
!- Test 1: rho-infinity-Bathe with rhoInf, splittingRatio, form,
!  forceEvaluation and dt. With dt, the object is initiated.
!- Test 2: Bathe without a sub table: gamma-Bathe with s = 1/2, not
!  initiated.
!- Test 3: the preset SDIRK3.
!- Test 4: a Butcher tableau. Each inner array of a is a row; c is the
!  sum of the rows when the table does not give it.
!- Test 5: the key gamma of the sub table gives the splitting ratio.
!- Test 6: a Runge-Kutta-Nystrom tableau with abar and bbar: Newmark-beta
!  with beta = 0.3, gamma = 0.6. Each inner array of abar is a row. The
!  method has one substep and works in the u-form.

PROGRAM main
USE GlobalData, ONLY: DFP
USE SequentialSolveSDAlgorithm2_Class, ONLY: SequentialSolveSDAlgorithm2_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(SequentialSolveSDAlgorithm2_) :: obj
CHARACTER(*), PARAMETER :: filename = "ImportFromToml_test_1.toml"
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

! Test 1: rho-infinity-Bathe
BLOCK
  REAL(DFP) :: b(3)

  ! b1 = (rhoInf + 1) / (2 s (rhoInf - 1) + 4)
  b(2) = 1.5_DFP / 3.4_DFP
  b(1) = 0.5_DFP - 0.4_DFP * b(2)
  b(3) = 0.5_DFP - 0.6_DFP * b(2)
  CALL obj%ImportFromToml(tomlName="timeIntegration", filename=filename)
  CALL OK(TRIM(obj%name) .EQ. "BATH", "name is BATH")
  CALL OK(obj%GetForm() .EQ. "A", "form is A")
  CALL OK(obj%GetForceEvaluation() .EQ. "E", "forceEvaluation is E")
  CALL OK(obj%IsInitiated(), "initiated because dt is given")
  CALL OK(ABS(obj%rhoInf - 0.5_DFP) .LT. tol .AND. &
          ABS(obj%splittingRatio - 0.6_DFP) .LT. tol, &
          "rhoInf and splittingRatio")
  CALL OK(ALL(ABS(obj%butcherB - b) .LT. tol), "weights of rho-Bathe")
  CALL OK(obj%GetTotalSubstep() .EQ. 2, "two substeps")
END BLOCK

! Test 2: gamma-Bathe with defaults
CALL obj%ImportFromToml(tomlName="timeIntegration2", filename=filename)
CALL OK(TRIM(obj%name) .EQ. "BATH", "Bathe: name is BATH")
CALL OK(ABS(obj%splittingRatio - 0.5_DFP) .LT. tol, &
        "Bathe: default splittingRatio")
CALL OK(ALL(ABS(obj%butcherB - 1.0_DFP / 3.0_DFP) .LT. tol), &
        "Bathe: weights of gamma-Bathe")
CALL OK(obj%GetForm() .EQ. "U", "Bathe: default form is U")
CALL OK(.NOT. obj%IsInitiated(), "Bathe: not initiated without dt")

! Test 3: SDIRK3
CALL obj%ImportFromToml(tomlName="timeIntegration3", filename=filename)
CALL OK(TRIM(obj%name) .EQ. "SDIRK3", "SDIRK3: name")
CALL OK(obj%IsInitiated() .AND. obj%GetTotalSubstep() .EQ. 3, &
        "SDIRK3: initiated, three substeps")

! Test 4: Butcher tableau
CALL obj%ImportFromToml(tomlName="timeIntegration4", filename=filename)
CALL OK(TRIM(obj%name) .EQ. "BUTCHER", "tableau: name")
CALL OK(ABS(obj%butcherA(2, 1) - 0.5_DFP) .LT. tol .AND. &
        ABS(obj%butcherA(1, 2)) .LT. tol, "tableau: inner arrays are rows")
CALL OK(ALL(ABS(obj%butcherC - [0.25_DFP, 0.75_DFP]) .LT. tol), &
        "tableau: c is the sum of the rows")
! not stiffly accurate: a third substep computes A(n+1)
CALL OK(obj%IsInitiated() .AND. obj%GetTotalSubstep() .EQ. 3, &
        "tableau: initiated, three substeps")

! Test 5: the key gamma
CALL obj%ImportFromToml(tomlName="timeIntegration5", filename=filename)
CALL OK(ABS(obj%splittingRatio - 0.6_DFP) .LT. tol, &
        "gamma gives the splitting ratio")

! Test 6: Runge-Kutta-Nystrom tableau
CALL obj%ImportFromToml(tomlName="timeIntegration6", filename=filename)
CALL OK(ALLOCATED(obj%butcherAbar) .AND. ALLOCATED(obj%butcherBbar), &
        "Nystrom tableau: abar and bbar read")
CALL OK(ABS(obj%butcherAbar(2, 1) - 0.2_DFP) .LT. tol .AND. &
        ABS(obj%butcherAbar(1, 2)) .LT. tol .AND. &
        ALL(ABS(obj%butcherBbar - [0.2_DFP, 0.3_DFP]) .LT. tol), &
        "Nystrom tableau: inner arrays of abar are rows, bbar")
CALL OK(obj%GetForm() .EQ. "U" .AND. obj%IsInitiated() .AND. &
        obj%GetTotalSubstep() .EQ. 1, &
        "Nystrom tableau: u-form, initiated, one substep")

END PROGRAM main
