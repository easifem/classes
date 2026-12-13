!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: ImportFromToml of SDAlgorithm1_ with upper case names
!
! The table [algo] of ImportFromToml_test_2.toml has
! methodName = "ALPHAMETHOD", forceEvaluation = "Evaluate" and dt = 0.5,
! and no sub table. The case of the names does not matter. The alpha
! method gets the default alpha = 0.5. Because dt is given, the object
! is initiated: tanmat = [2, 0.5], rhs_f1 = 0, rhs_f2 = 1 and
! GetForceTime(0) = 0.25.
!
! The table [algo2] has an empty sub table [algo2.alphaMethod]. It also
! gives alpha = 0.5.
!
! A second import resets the object first, so the values of [algo] do
! not stay.

PROGRAM main
USE GlobalData, ONLY: DFP
USE SDAlgorithm1_Class, ONLY: SDAlgorithm1_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "ImportFromToml_test_2.toml"
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
TYPE(SDAlgorithm1_) :: obj

! Test 1: upper case names and no sub table
BLOCK
  CALL obj%ImportFromToml(tomlName="algo", filename=filename)
  CALL OK(obj%name .EQ. "ALPH", "algo: name")
  CALL OK(ABS(obj%alpha - 0.5_DFP) .LT. tol, "algo: alpha = 0.5")
  CALL OK(obj%GetForceEvaluation() .EQ. "E", "algo: evaluate")
  CALL OK(obj%IsInitiated(), "algo: initiated")
  CALL OK(ABS(obj%tanmat(1) - 2.0_DFP) .LT. tol .AND. &
          ABS(obj%tanmat(2) - 0.5_DFP) .LT. tol, "algo: tanmat")
  CALL OK(ABS(obj%rhs_f1) .LT. tol .AND. &
          ABS(obj%rhs_f2 - 1.0_DFP) .LT. tol, "algo: rhs_f")
  CALL OK(ABS(obj%GetForceTime(0.0_DFP) - 0.25_DFP) .LT. tol, &
          "algo: GetForceTime(0) = 0.25")
END BLOCK

! Test 2: empty sub table, and the import resets the object
BLOCK
  CALL obj%ImportFromToml(tomlName="algo2", filename=filename)
  CALL OK(ABS(obj%alpha - 0.5_DFP) .LT. tol, "algo2: alpha = 0.5")
  CALL OK(obj%GetForceEvaluation() .EQ. "I", "algo2: interpolate")
  CALL OK(.NOT. obj%IsInitiated(), "algo2: not initiated")
  CALL OK(ABS(obj%dt) .LT. tol, "algo2: dt = 0")
END BLOCK

END PROGRAM main
