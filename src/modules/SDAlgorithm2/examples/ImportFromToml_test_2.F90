!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: ImportFromToml of SDAlgorithm2_ for Trapezoidal and
!   Collocation
!
! ImportFromToml_test_2.toml has three tables.
!
!- [trap]: methodName = "Trapezoidal" is the Newmark method (name NEWM),
!  with beta = 0.3, gamma = 0.6 from [trap.Trapezoidal] and form = "a"
!  (case insensitive). There is no dt, so the object is not initiated.
!- [coll]: methodName = "Collocation" with theta = 1.2 and the default
!  beta = 1/6, gamma = 1/2. dt = 0.1 is given, so the object is
!  initiated and GetForceTime(0) = 0.12.
!- [coll2]: methodName = "collocation" without a sub table gives the
!  defaults, theta = 1.4.

PROGRAM main
USE GlobalData, ONLY: DFP
USE SDAlgorithm2_Class, ONLY: SDAlgorithm2_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "ImportFromToml_test_2.toml"
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
TYPE(SDAlgorithm2_) :: obj

! Test 1: Trapezoidal with the a-form
BLOCK
  CALL obj%ImportFromToml(tomlName="trap", filename=filename)
  CALL OK(obj%name .EQ. "NEWM", "trap: name = NEWM")
  CALL OK(ABS(obj%beta - 0.3_DFP) .LT. tol, "trap: beta = 0.3")
  CALL OK(ABS(obj%gamma - 0.6_DFP) .LT. tol, "trap: gamma = 0.6")
  CALL OK(obj%GetForm() .EQ. "A", "trap: form = A")
  CALL OK(obj%GetForceEvaluation() .EQ. "I", "trap: interpolate")
  CALL OK(.NOT. obj%IsInitiated(), "trap: not initiated")
END BLOCK

! Test 2: Collocation with theta and dt
BLOCK
  CALL obj%ImportFromToml(tomlName="coll", filename=filename)
  CALL OK(obj%name .EQ. "COLL", "coll: name = COLL")
  CALL OK(ABS(obj%theta - 1.2_DFP) .LT. tol, "coll: theta = 1.2")
  CALL OK(ABS(obj%beta - 1.0_DFP / 6.0_DFP) .LT. tol, &
          "coll: default beta = 1/6")
  CALL OK(obj%GetForm() .EQ. "U", "coll: form = U")
  CALL OK(obj%IsInitiated(), "coll: initiated")
  CALL OK(ABS(obj%GetForceTime(0.0_DFP) - 0.12_DFP) .LT. tol, &
          "coll: GetForceTime(0) = 0.12")
END BLOCK

! Test 3: Collocation without a sub table
BLOCK
  CALL obj%ImportFromToml(tomlName="coll2", filename=filename)
  CALL OK(obj%name .EQ. "COLL", "coll2: name = COLL")
  CALL OK(ABS(obj%theta - 1.4_DFP) .LT. tol, "coll2: theta = 1.4")
  CALL OK(.NOT. obj%IsInitiated(), "coll2: not initiated")
END BLOCK

END PROGRAM main
