!> author: Shion Shimizu
! date: 2026-11-25
! summary: Number of parameters of the linear elastic model
!
! Isotropic elasticity has two parameters, the bulk and shear modulus.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE LinearElasticModel_Class, ONLY: LinearElasticModel_
USE Test_Method, ONLY: OK

IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: two parameters
BLOCK
  TYPE(LinearElasticModel_) :: obj

  CALL OK(obj%GetTotalProps() .EQ. 2, "GetTotalProps: two parameters")
END BLOCK
END PROGRAM main
