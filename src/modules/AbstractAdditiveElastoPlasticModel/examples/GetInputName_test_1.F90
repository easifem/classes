!> author: Shion Shimizu
! date: 2026-11-25
! summary: Name of an input
!
! The elastic constants first, then the plastic inputs.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE LinearElasticModel_Class, ONLY: LinearElasticModel_
USE PlasticTestModel_Class, ONLY: PlasticTestModel_
USE Test_Method, ONLY: OK

IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: E first, yieldStress last
BLOCK
  TYPE(PlasticTestModel_) :: obj
  TYPE(LinearElasticModel_) :: linear

  CALL linear%SetBulkShearModulus(bulkModulus=100.0_DFP, &
                                  shearModulus=60.0_DFP)
  CALL obj%SetElasticModel(linear)

  CALL OK(obj%GetInputName(1) .EQ. "youngsModulus" .AND. &
          obj%GetInputName(6) .EQ. "yieldStress", "GetInputName: names")
END BLOCK
END PROGRAM main
