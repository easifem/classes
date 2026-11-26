!> author: Shion Shimizu
! date: 2026-11-25
! summary: Name of an input of the model itself
!
! The default is the name of the own parameter.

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

  CALL OK(obj%GetOwnInputName(1) .EQ. "yieldStress", &
          "GetOwnInputName: yieldStress")
END BLOCK
END PROGRAM main
