!> author: Shion Shimizu
! date: 2026-11-25
! summary: True if the material must give an input
!
! The yield stress is required, the elastic constants one by one are not.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE LinearElasticModel_Class, ONLY: LinearElasticModel_
USE PlasticTestModel_Class, ONLY: PlasticTestModel_
USE Test_Method, ONLY: OK

IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: required inputs
BLOCK
  TYPE(PlasticTestModel_) :: obj
  TYPE(LinearElasticModel_) :: linear

  CALL linear%SetBulkShearModulus(bulkModulus=100.0_DFP, &
                                  shearModulus=60.0_DFP)
  CALL obj%SetElasticModel(linear)

  CALL OK(.NOT. obj%IsInputRequired(1), "IsInputRequired: E")
  CALL OK(obj%IsInputRequired(6), "IsInputRequired: yieldStress")
END BLOCK
END PROGRAM main
