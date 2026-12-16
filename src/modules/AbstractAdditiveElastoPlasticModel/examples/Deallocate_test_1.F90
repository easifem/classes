!> author: Shion Shimizu
! date: 2026-11-25
! summary: Deallocate the model and its elastic model
!
! After Deallocate the model has no elastic block.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE LinearElasticModel_Class, ONLY: LinearElasticModel_
USE PlasticTestModel_Class, ONLY: PlasticTestModel_
USE Test_Method, ONLY: OK

IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: no elastic block after Deallocate
BLOCK
  TYPE(PlasticTestModel_) :: obj
  TYPE(LinearElasticModel_) :: linear

  CALL linear%SetBulkShearModulus(bulkModulus=100.0_DFP, &
                                  shearModulus=60.0_DFP)
  CALL obj%SetElasticModel(linear)

  CALL obj%DEALLOCATE()
  CALL OK(obj%GetElasticPropsSize() .EQ. 0, "Deallocate: no elastic model")
  CALL OK(obj%GetName() .EQ. "", "Deallocate: no name")
END BLOCK
END PROGRAM main
