!> author: Shion Shimizu
! date: 2026-12-17
! summary: ImportFromToml of SDAlgorithm2_ for Houbolt
!
! ImportFromToml_test_3.toml has two tables.
!
!- [houb]: methodName = "Houbolt" with dt = 0.1, so the object is
!  initiated, and tanmat = (2/dt^2, 11/(6 dt), 1).
!- [houb2]: methodName = "houbolt" with the a-form and the evaluate
!  option. There is no dt, so the object is not initiated.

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
  CALL OK(ALL(ABS(obj%tanmat - [200.0_DFP, 110.0_DFP / 6.0_DFP, &
                                1.0_DFP]) .LT. tol), "houb: tanmat")
END BLOCK

! Test 2: a-form and evaluate option
BLOCK
  CALL obj%ImportFromToml(tomlName="houb2", filename=filename)
  CALL OK(obj%name .EQ. "HOUB", "houb2: name = HOUB")
  CALL OK(obj%GetForm() .EQ. "A", "houb2: form = A")
  CALL OK(obj%GetForceEvaluation() .EQ. "E", "houb2: evaluate")
  CALL OK(.NOT. obj%IsInitiated(), "houb2: not initiated")
END BLOCK

END PROGRAM main
