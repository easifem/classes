!> author: Shion Shimizu
! date: 2026-12-26
! summary: ImportFromToml of SingleSolveSDAlgorithm2_
!
! The file ImportFromToml_test_1.toml has five tables. They use the
! keys of SDAlgorithm2_.
!
!- Test 1: HHT-alpha with form, forceEvaluation and dt. The defaults of
!  beta and gamma follow the alpha that was read. With dt, the object
!  is initiated.
!- Test 2: Newmark-beta without the other keys: defaults, not
!  initiated.
!- Test 3: generalized-alpha. alphaF of the table replaces the value
!  from rhoInf, and beta and gamma follow the final alphaM and alphaF.
!- Test 4: collocation with theta = 1.2.
!- Test 5: the name and the sub table "houbolt" in lower case.

PROGRAM main
USE GlobalData, ONLY: DFP
USE SingleSolveSDAlgorithm2_Class, ONLY: SingleSolveSDAlgorithm2_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(SingleSolveSDAlgorithm2_) :: obj
CHARACTER(*), PARAMETER :: filename = "ImportFromToml_test_1.toml"
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

! Test 1: HHT-alpha
CALL obj%ImportFromToml(tomlName="timeIntegration", filename=filename)

CALL OK(TRIM(obj%name) .EQ. "HHTA", "name is HHTA")
CALL OK(obj%GetForm() .EQ. "A", "form is A")
CALL OK(obj%GetForceEvaluation() .EQ. "E", "forceEvaluation is E")
CALL OK(obj%IsInitiated(), "initiated because dt is given")
CALL OK(ABS(obj%forceTime(1) - 0.9_DFP) .LT. tol, &
        "HHT forceTime = 1 + alpha")
CALL OK(ABS(obj%alphaF - 0.1_DFP) .LT. tol, "alphaF = -alpha")
CALL OK(ABS(obj%alphaM) .LT. tol, "alphaM = 0 for HHT")
! beta = (1-alpha)^2/4 = 0.3025, tanmat(3) = (1+alpha) beta dt^2
CALL OK(ABS(obj%beta - 0.3025_DFP) .LT. tol, &
        "default beta follows the alpha read")
CALL OK(ABS(obj%tanmat(3, 1) - 0.9_DFP * 0.3025_DFP * 0.01_DFP) .LT. tol, &
        "a-form tanmat(3)")

! Test 2: Newmark-beta with defaults
CALL obj%ImportFromToml(tomlName="timeIntegration2", filename=filename)

CALL OK(TRIM(obj%name) .EQ. "NEWM", "name is NEWM")
CALL OK(obj%GetForm() .EQ. "U", "default form is U")
CALL OK(obj%GetForceEvaluation() .EQ. "I", &
        "default forceEvaluation is I")
CALL OK(.NOT. obj%IsInitiated(), "not initiated without dt")

! Test 3: generalized-alpha, rhoInf = 0.5 gives alphaM = 0, and
! alphaF = 0.4 replaces 1/3
CALL obj%ImportFromToml(tomlName="timeIntegration3", filename=filename)

CALL OK(TRIM(obj%name) .EQ. "GENA", "name is GENA")
CALL OK(ABS(obj%alphaM) .LT. tol, "alphaM from rhoInf")
CALL OK(ABS(obj%alphaF - 0.4_DFP) .LT. tol, "alphaF from the table")
CALL OK(ABS(obj%gamma - 0.9_DFP) .LT. tol, "gamma = 1/2 - alphaM + alphaF")
CALL OK(ABS(obj%beta - 0.49_DFP) .LT. tol, &
        "beta = (1 - alphaM + alphaF)^2/4")
CALL OK(ABS(obj%forceTime(1) - 0.6_DFP) .LT. tol, &
        "forceTime = 1 - alphaF")

! Test 4: collocation
CALL obj%ImportFromToml(tomlName="timeIntegration4", filename=filename)

CALL OK(TRIM(obj%name) .EQ. "COLL", "name is COLL")
CALL OK(ABS(obj%theta - 1.2_DFP) .LT. tol, "theta from the table")
CALL OK(ABS(obj%beta - 1.0_DFP / 6.0_DFP) .LT. tol, "default beta = 1/6")
CALL OK(ABS(obj%substepTime(1) - 1.2_DFP) .LT. tol, "substepTime = theta")

! Test 5: Houbolt in lower case
CALL obj%ImportFromToml(tomlName="timeIntegration5", filename=filename)

CALL OK(TRIM(obj%name) .EQ. "HOUB", "name is HOUB")
CALL OK(ABS(obj%gamma - 0.5_DFP) .LT. tol, "gamma1 from the table")
CALL OK(ABS(obj%beta - 0.5_DFP) .LT. tol, "beta1 = (1/2 + gamma1)/2")

END PROGRAM main
