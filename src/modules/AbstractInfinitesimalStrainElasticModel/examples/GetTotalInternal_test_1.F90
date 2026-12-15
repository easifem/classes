!> author: Shion Shimizu
! date: 2026-11-25
! summary: An elastic model has no internal variables

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE LinearElasticModel_Class, ONLY: LinearElasticModel_
USE Test_Method, ONLY: OK

IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: zero internal variables, not plastic
BLOCK
  TYPE(LinearElasticModel_) :: obj

  CALL OK(obj%GetTotalInternal() .EQ. 0, "GetTotalInternal: zero")
  CALL OK(obj%GetPlasticStrainSize() .EQ. 0, &
          "GetTotalInternal: no plastic strain")
END BLOCK
END PROGRAM main
