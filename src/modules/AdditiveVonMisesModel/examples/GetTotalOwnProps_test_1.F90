!> author: Shion Shimizu
! date: 2026-11-26
! summary: Number of own parameters
!
! Three own parameters; with the isotropic elastic block the model has
! five parameters and eight inputs.

PROGRAM main
USE AdditiveVonMisesModel_Class, ONLY: AdditiveVonMisesModel_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE LinearElasticModel_Class, ONLY: LinearElasticModel_
USE Test_Method, ONLY: OK

IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: own and total counts
BLOCK
  TYPE(AdditiveVonMisesModel_) :: obj
  TYPE(LinearElasticModel_) :: linear

  CALL OK(obj%GetTotalOwnProps() .EQ. 3, "GetTotalOwnProps: 3")

  CALL obj%SetElasticModel(linear)
  CALL OK(obj%GetTotalProps() .EQ. 5, "GetTotalOwnProps: total 5")
  CALL OK(obj%GetTotalInputs() .EQ. 8, "GetTotalOwnProps: inputs 8")
END BLOCK
END PROGRAM main
