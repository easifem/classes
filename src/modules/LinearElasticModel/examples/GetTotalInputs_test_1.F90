!> author: Shion Shimizu
! date: 2026-11-25
! summary: Number of inputs of the linear elastic model
!
! The inputs are the five isotropic elastic constants.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE LinearElasticModel_Class, ONLY: LinearElasticModel_
USE Test_Method, ONLY: OK

IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: five inputs
BLOCK
  TYPE(LinearElasticModel_) :: obj

  CALL OK(obj%GetTotalInputs() .EQ. 5, "GetTotalInputs: five inputs")
END BLOCK
END PROGRAM main
