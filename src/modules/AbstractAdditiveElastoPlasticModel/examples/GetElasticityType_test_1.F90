!> author: Shion Shimizu
! date: 2026-11-25
! summary: Elasticity type of the elastic model
!
! Isotropic for the linear elastic model, zero without one.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ElasticityOpt_Class, ONLY: TypeElasticityOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE LinearElasticModel_Class, ONLY: LinearElasticModel_
USE PlasticTestModel_Class, ONLY: PlasticTestModel_
USE Test_Method, ONLY: OK

IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: none and linear
BLOCK
  TYPE(PlasticTestModel_) :: obj
  TYPE(LinearElasticModel_) :: linear

  CALL linear%SetBulkShearModulus(bulkModulus=100.0_DFP, &
                                  shearModulus=60.0_DFP)

  CALL OK(obj%GetElasticityType() .EQ. 0, "GetElasticityType: none")
  CALL obj%SetElasticModel(linear)
  CALL OK(obj%GetElasticityType() .EQ. TypeElasticityOpt%isotropic, &
          "GetElasticityType: isotropic")
END BLOCK
END PROGRAM main
