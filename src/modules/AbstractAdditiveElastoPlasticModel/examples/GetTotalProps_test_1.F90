!> author: Shion Shimizu
! date: 2026-11-25
! summary: Number of parameters
!
! The elastic block plus the plastic parameters.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE LinearElasticModel_Class, ONLY: LinearElasticModel_
USE PlasticTestModel_Class, ONLY: PlasticTestModel_
USE Test_Method, ONLY: OK

IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: two plus one
BLOCK
  TYPE(PlasticTestModel_) :: obj
  TYPE(LinearElasticModel_) :: linear

  CALL linear%SetBulkShearModulus(bulkModulus=100.0_DFP, &
                                  shearModulus=60.0_DFP)
  CALL obj%SetElasticModel(linear)

  CALL OK(obj%GetTotalProps() .EQ. 3, "GetTotalProps: elastic and own")
END BLOCK
END PROGRAM main
