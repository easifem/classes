!> author: Shion Shimizu
! date: 2026-11-25
! summary: The name of an internal variable of an elastic model is empty

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE LinearElasticModel_Class, ONLY: LinearElasticModel_
USE Test_Method, ONLY: OK

IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: empty name
BLOCK
  TYPE(LinearElasticModel_) :: obj

  CALL OK(LEN(obj%GetInternalName(1)) .EQ. 0, "GetInternalName: empty")
END BLOCK
END PROGRAM main
