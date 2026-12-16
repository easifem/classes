!> author: Shion Shimizu
! date: 2026-11-26
! summary: Number of plastic parameters
!
! Three plastic parameters; with the isotropic elastic block the model has
! five parameters and eight inputs.

PROGRAM main
USE AdditiveVonMisesModel_Class, ONLY: AdditiveVonMisesModel_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE LinearElasticModel_Class, ONLY: LinearElasticModel_
USE Test_Method, ONLY: OK

IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: plastic and total counts
BLOCK
  TYPE(AdditiveVonMisesModel_) :: obj
  TYPE(LinearElasticModel_) :: linear

  CALL OK(obj%GetTotalPlasticProps() .EQ. 3, "GetTotalPlasticProps: 3")

  CALL obj%SetElasticModel(linear)
  CALL OK(obj%GetTotalProps() .EQ. 5, "GetTotalPlasticProps: total 5")
  CALL OK(obj%GetTotalInputs() .EQ. 8, "GetTotalPlasticProps: inputs 8")
END BLOCK
END PROGRAM main
