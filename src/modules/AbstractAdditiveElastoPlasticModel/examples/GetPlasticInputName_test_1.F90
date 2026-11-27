!> author: Shion Shimizu
! date: 2026-11-25
! summary: Name of a plastic input
!
! The default is the name of the plastic parameter.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE PlasticTestModel_Class, ONLY: PlasticTestModel_
USE Test_Method, ONLY: OK

IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: yieldStress
BLOCK
  TYPE(PlasticTestModel_) :: obj

  CALL OK(obj%GetPlasticInputName(1) .EQ. "yieldStress", &
          "GetPlasticInputName: yieldStress")
END BLOCK
END PROGRAM main
