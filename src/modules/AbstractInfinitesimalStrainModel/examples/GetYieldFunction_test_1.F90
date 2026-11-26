!> author: Shion Shimizu
! date: 2026-11-23
! summary: Default yield function
!
! A model without a yield surface returns -1.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ElasticTestModel_Class, ONLY: ElasticTestModel_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE Test_Method, ONLY: OK

IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

CALL e%SetQuietMode(math%yes)

! Test 1: the default is -1
BLOCK
  TYPE(ElasticTestModel_) :: obj
  REAL(DFP) :: stress(6), internal(2), f

  stress = math%zero
  internal = math%zero
  f = obj%GetYieldFunction(props=[100.0_DFP, 60.0_DFP], stress=stress, &
                           internal=internal)
  CALL OK(ABS(f + math%one) .LT. tol, "GetYieldFunction: -1")
END BLOCK
END PROGRAM main
