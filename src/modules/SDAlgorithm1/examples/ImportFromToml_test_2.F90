!> author: Vikas Sharma, Ph. D.
! date: 2026-12-05
! summary: ImportFromToml of SDAlgorithm1_
!
! The table [algo] of ImportFromToml_test_2.toml selects the alpha
! method with alpha = 1, forceEvaluation = "evaluate" and dt = 0.2.
! Because dt is given, ImportFromToml calls Initiate(dt): the object is
! initiated with tanmat = [5, 1], rhs_f1 = 0 and rhs_f2 = 1.
!
! The table [algo2] is empty. It gives the alpha method with the default
! alpha = 0.5 and interpolation. There is no dt, so the object is not
! initiated until Initiate is called.

PROGRAM main
USE GlobalData, ONLY: DFP
USE SDAlgorithm1_Class, ONLY: SDAlgorithm1_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "ImportFromToml_test_2.toml"
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
TYPE(SDAlgorithm1_) :: obj

! Test 1: all keys given, with dt
BLOCK
  CALL obj%ImportFromToml(tomlName="algo", filename=filename)
  CALL OK(obj%name .EQ. "ALPH", "algo: name")
  CALL OK(ABS(obj%alpha - 1.0_DFP) .LT. tol, "algo: alpha = 1")
  CALL OK(obj%GetForceEvaluation() .EQ. "E", "algo: evaluate")
  CALL OK(obj%IsInitiated(), "algo: initiated")
  CALL OK(ABS(obj%tanmat(1) - 5.0_DFP) .LT. tol .AND. &
          ABS(obj%tanmat(2) - 1.0_DFP) .LT. tol, "algo: tanmat")
  CALL OK(ABS(obj%rhs_f1) .LT. tol .AND. &
          ABS(obj%rhs_f2 - 1.0_DFP) .LT. tol, "algo: rhs_f")
END BLOCK

! Test 2: empty table, defaults and no dt
BLOCK
  CALL obj%ImportFromToml(tomlName="algo2", filename=filename)
  CALL OK(ABS(obj%alpha - 0.5_DFP) .LT. tol, "algo2: alpha = 0.5")
  CALL OK(obj%GetForceEvaluation() .EQ. "I", "algo2: interpolate")
  CALL OK(.NOT. obj%IsInitiated(), "algo2: not initiated")
  CALL obj%Initiate(dt=0.1_DFP)
  CALL OK(ABS(obj%rhs_f2 - 0.5_DFP) .LT. tol, "algo2: rhs_f2 = 0.5")
END BLOCK

END PROGRAM main
