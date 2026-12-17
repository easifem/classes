!> author: Shion Shimizu
! date: 2026-12-17
! summary: ImportFromToml of SDAlgorithm2_ for Houbolt
!
! ImportFromToml_test_3.toml has two tables.
!
!- [houb]: methodName = "Houbolt" with dt = 0.1 and no sub table. So
!  gamma1 = 3/2, the object is initiated, and
!  tanmat = (2/dt^2, 3/(2 dt), 1).
!- [houb2]: methodName = "houbolt" with the a-form, the evaluate option
!  and gamma1 = 1/2 from [houb2.houbolt], so beta1 = 1/2. There is no dt,
!  so the object is not initiated.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE SDAlgorithm2_Class, ONLY: SDAlgorithm2_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "ImportFromToml_test_3.toml"
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
TYPE(SDAlgorithm2_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: Houbolt with dt
BLOCK
  CALL obj%ImportFromToml(tomlName="houb", filename=filename)
  CALL OK(obj%name .EQ. "HOUB", "houb: name = HOUB")
  CALL OK(obj%GetForm() .EQ. "U", "houb: form = U")
  CALL OK(obj%IsInitiated(), "houb: initiated")
  CALL OK(ABS(obj%gamma - 1.5_DFP) .LT. tol, "houb: default gamma1")
  CALL OK(ALL(ABS(obj%tanmat - [200.0_DFP, 15.0_DFP, 1.0_DFP]) &
              .LT. tol), "houb: tanmat")
END BLOCK

! Test 2: a-form and evaluate option
BLOCK
  CALL obj%ImportFromToml(tomlName="houb2", filename=filename)
  CALL OK(obj%name .EQ. "HOUB", "houb2: name = HOUB")
  CALL OK(obj%GetForm() .EQ. "A", "houb2: form = A")
  CALL OK(obj%GetForceEvaluation() .EQ. "E", "houb2: evaluate")
  CALL OK(ABS(obj%gamma - 0.5_DFP) .LT. tol, "houb2: gamma1 = 1/2")
  CALL OK(ABS(obj%beta - 0.5_DFP) .LT. tol, "houb2: beta1 = 1/2")
  CALL OK(.NOT. obj%IsInitiated(), "houb2: not initiated")
END BLOCK

END PROGRAM main
